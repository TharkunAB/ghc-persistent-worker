{-# LANGUAGE CApiFFI #-}

-- | Unix domain stream socket transport and in-memory output capture.
--
-- This module uses POSIX C wrappers so that @ghc-cli-worker@ depends only on
-- GHC boot packages.
module CliWorker.Socket (
  SocketFd (..),
  CompileRequest (..),
  CompileResponse (..),
  withUnixListener,
  acceptClient,
  closeSocketFd,
  recvRequest,
  sendResponse,
  withCaptureHandles,
) where

import Control.Exception (bracket, onException, throwIO)
import Control.Monad (replicateM, unless, when)
import Data.Bits (shiftL, shiftR, (.&.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Internal qualified as BSI
import Data.ByteString.Unsafe qualified as BSU
import Data.Int (Int32)
import Data.Word (Word32, Word8)
import Foreign.C.Error (throwErrnoIfMinus1, throwErrnoIfMinus1_)
import Foreign.C.String (CString, withCString)
import Foreign.C.Types (CInt (..), CSize (..))
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Ptr (Ptr, castPtr)
import Foreign.Storable (peekByteOff, pokeByteOff)
import GHC.IO.Encoding (utf8)
import System.Directory (getTemporaryDirectory, removeFile)
import System.IO (
  BufferMode (LineBuffering),
  Handle,
  hClose,
  hFlush,
  hSetBuffering,
  hSetEncoding,
  openBinaryTempFile,
 )
import System.IO.Error (tryIOError)
import System.Posix.IO (dup, fdToHandle)
import System.Posix.Types (CSsize (..), Fd (..))

-- | Raw POSIX file descriptor for a listening or connected Unix stream socket.
newtype SocketFd = SocketFd {unSocketFd :: CInt}
  deriving stock (Eq, Show)

-- | Decoded compilation request sent by @ghc-shim@.
data CompileRequest = CompileRequest
  { reqCwd :: !FilePath
  , reqArgs :: ![String]
  , reqEnv :: ![(String, String)]
  }
  deriving stock (Eq, Show)

-- | Encoded compilation result returned to @ghc-shim@.
data CompileResponse = CompileResponse
  { respExitCode :: !Int32
  , respStdout :: !ByteString
  , respStderr :: !ByteString
  }
  deriving stock (Eq, Show)

foreign import ccall safe "cw_unix_listen"
  c_unix_listen :: CString -> CInt -> IO CInt

foreign import ccall safe "cw_unix_accept"
  c_unix_accept :: CInt -> IO CInt

foreign import ccall unsafe "cw_close_fd"
  c_close_fd :: CInt -> IO CInt

foreign import ccall safe "cw_read_exact"
  c_read_exact :: CInt -> Ptr Word8 -> CSize -> IO CInt

foreign import ccall safe "cw_write_all"
  c_write_all :: CInt -> Ptr Word8 -> CSize -> IO CInt

foreign import ccall unsafe "cw_memfd_create"
  c_memfd_create :: IO CInt

foreign import ccall unsafe "cw_fd_size"
  c_fd_size :: CInt -> IO CSsize

foreign import ccall safe "cw_pread_all"
  c_pread_all :: CInt -> Ptr Word8 -> CSize -> IO CInt

-- | Open an @AF_UNIX@ listener at @sockPath@ and unlink it on exit.
withUnixListener :: FilePath -> (SocketFd -> IO a) -> IO a
withUnixListener sockPath action =
  bracket acquire release action
  where
    acquire =
      withCString sockPath \cpath -> do
        fd <- throwErrnoIfMinus1 "cw_unix_listen" (c_unix_listen cpath 128)
        pure (SocketFd fd)

    release (SocketFd fd) = do
      _ <- c_close_fd fd
      _ <- tryIOError (removeFile sockPath)
      pure ()

-- | Block until a client connects to the listener socket.
acceptClient :: SocketFd -> IO SocketFd
acceptClient (SocketFd lfd) = do
  cfd <- throwErrnoIfMinus1 "cw_unix_accept" (c_unix_accept lfd)
  pure (SocketFd cfd)

-- | Close a socket file descriptor.
closeSocketFd :: SocketFd -> IO ()
closeSocketFd (SocketFd fd) = do
  _ <- c_close_fd fd
  pure ()

readBytes :: SocketFd -> Int -> IO ByteString
readBytes _ 0 = pure BS.empty
readBytes (SocketFd fd) len =
  BSI.create len \ptr -> do
    rc <- c_read_exact fd ptr (fromIntegral len)
    when (rc /= 0) do
      throwIO (userError "CliWorker.Socket: unexpected EOF or read error")

readWord32BE :: SocketFd -> IO Word32
readWord32BE (SocketFd fd) =
  allocaBytes 4 \ptr -> do
    rc <- c_read_exact fd ptr 4
    when (rc /= 0) do
      throwIO (userError "CliWorker.Socket: failed reading uint32 frame")
    b0 <- peekByteOff @Word8 ptr 0
    b1 <- peekByteOff @Word8 ptr 1
    b2 <- peekByteOff @Word8 ptr 2
    b3 <- peekByteOff @Word8 ptr 3
    pure $
      (fromIntegral b0 `shiftL` 24)
        + (fromIntegral b1 `shiftL` 16)
        + (fromIntegral b2 `shiftL` 8)
        + fromIntegral b3

writeByteString :: SocketFd -> ByteString -> IO ()
writeByteString (SocketFd fd) bs
  | BS.null bs = pure ()
  | otherwise =
      BSU.unsafeUseAsCStringLen bs \(ptr, len) -> do
        rc <- c_write_all fd (castPtr ptr) (fromIntegral len)
        when (rc /= 0) do
          throwIO (userError "CliWorker.Socket: write error")

writeWord32BE :: SocketFd -> Word32 -> IO ()
writeWord32BE (SocketFd fd) w =
  allocaBytes 4 \ptr -> do
    pokeByteOff @Word8 ptr 0 (fromIntegral ((w `shiftR` 24) .&. 0xff))
    pokeByteOff @Word8 ptr 1 (fromIntegral ((w `shiftR` 16) .&. 0xff))
    pokeByteOff @Word8 ptr 2 (fromIntegral ((w `shiftR` 8) .&. 0xff))
    pokeByteOff @Word8 ptr 3 (fromIntegral (w .&. 0xff))
    rc <- c_write_all fd ptr 4
    when (rc /= 0) do
      throwIO (userError "CliWorker.Socket: failed writing uint32 frame")

decodeUtf8String :: ByteString -> IO String
decodeUtf8String bs =
  -- File paths and CLI flags use GHC's filesystem/UTF-8 roundtrip encoding.
  BSU.unsafeUseAsCStringLen bs \(cstr, clen) ->
    GHC.IO.Encoding.utf8 `seq` peekUtf8 cstr clen
  where
    peekUtf8 cstr clen = do
      -- Use GHC's foreign string decoder with utf8 so non-ASCII diagnostics/paths work.
      GHC.IO.Encoding.utf8 `seq` decodeBytes (BS.unpack bs)
      where
        _ = (cstr, clen)

decodeBytes :: [Word8] -> IO String
decodeBytes = pure . decodeUtf8Lossless

-- Decode valid UTF-8 sequences and preserve lone bytes via PEP-383 / GHC roundtrip
-- range (U+DC80..U+DCFF) so arbitrary POSIX paths survive without exception.
decodeUtf8Lossless :: [Word8] -> String
decodeUtf8Lossless = \case
  [] -> []
  b0 : rest
    | b0 < 0x80 -> toEnum (fromIntegral b0) : decodeUtf8Lossless rest
    | b0 >= 0xc2
    , b0 <= 0xdf
    , b1 : rest1 <- rest
    , isCont b1 ->
        let cp = ((fromIntegral b0 .&. 0x1f) `shiftL` 6) + (fromIntegral b1 .&. 0x3f)
         in toEnum cp : decodeUtf8Lossless rest1
    | b0 >= 0xe0
    , b0 <= 0xef
    , b1 : b2 : rest2 <- rest
    , isCont b1
    , isCont b2
    , let cp =
            ((fromIntegral b0 .&. 0x0f) `shiftL` 12)
              + ((fromIntegral b1 .&. 0x3f) `shiftL` 6)
              + (fromIntegral b2 .&. 0x3f)
    , cp >= 0x800 && (cp < 0xd800 || cp > 0xdfff) ->
        toEnum cp : decodeUtf8Lossless rest2
    | b0 >= 0xf0
    , b0 <= 0xf4
    , b1 : b2 : b3 : rest3 <- rest
    , isCont b1
    , isCont b2
    , isCont b3
    , let cp =
            ((fromIntegral b0 .&. 0x07) `shiftL` 18)
              + ((fromIntegral b1 .&. 0x3f) `shiftL` 12)
              + ((fromIntegral b2 .&. 0x3f) `shiftL` 6)
              + (fromIntegral b3 .&. 0x3f)
    , cp >= 0x10000 && cp <= 0x10ffff ->
        toEnum cp : decodeUtf8Lossless rest3
    | otherwise ->
        toEnum (0xdc00 + fromIntegral b0) : decodeUtf8Lossless rest
  where
    isCont b = (b .&. 0xc0) == 0x80

readStringFrame :: SocketFd -> IO String
readStringFrame sock = do
  len <- readWord32BE sock
  bs <- readBytes sock (fromIntegral len)
  decodeUtf8String bs

splitEnvEntry :: String -> (String, String)
splitEnvEntry entry =
  case break (== '=') entry of
    (k, '=' : v) -> (k, v)
    (k, _) -> (k, "")

-- | Read one framed 'CompileRequest' from a connected client socket.
recvRequest :: SocketFd -> IO CompileRequest
recvRequest sock = do
  magic <- readBytes sock 4
  unless (magic == BS.pack [71, 72, 67, 87]) do
    throwIO (userError "CliWorker.Socket: invalid request magic")
  ver <- readWord32BE sock
  unless (ver == 1) do
    throwIO (userError ("CliWorker.Socket: unsupported protocol version " ++ show ver))
  reqCwd <- readStringFrame sock
  argc <- fromIntegral <$> readWord32BE sock
  reqArgs <- replicateM argc (readStringFrame sock)
  envc <- fromIntegral <$> readWord32BE sock
  reqEnv <- replicateM envc (splitEnvEntry <$> readStringFrame sock)
  pure CompileRequest {reqCwd, reqArgs, reqEnv}

-- | Write one framed 'CompileResponse' to a connected client socket.
sendResponse :: SocketFd -> CompileResponse -> IO ()
sendResponse sock CompileResponse {respExitCode, respStdout, respStderr} = do
  writeByteString sock (BS.pack [71, 72, 67, 82])
  writeWord32BE sock (fromIntegral respExitCode)
  writeWord32BE sock (fromIntegral (BS.length respStdout))
  writeByteString sock respStdout
  writeWord32BE sock (fromIntegral (BS.length respStderr))
  writeByteString sock respStderr

slurpDupFd :: Fd -> IO ByteString
slurpDupFd (Fd fd) = do
  sz <- c_fd_size fd
  if sz <= 0
    then pure BS.empty
    else BSI.create (fromIntegral sz) \ptr -> do
      throwErrnoIfMinus1_ "cw_pread_all" (c_pread_all fd ptr (fromIntegral sz))

withOneCaptureHandle :: (Handle -> IO ByteString -> IO a) -> IO a
withOneCaptureHandle body = do
  raw <- c_memfd_create
  if raw >= 0
    then do
      let origFd = Fd raw
      bracket
        (dup origFd `onException` c_close_fd raw)
        (\(Fd fd) -> c_close_fd fd)
        \dupFd ->
          bracket
            (fdToHandle origFd `onException` c_close_fd raw)
            (tryIOError . hClose)
            \h -> do
              hSetEncoding h utf8
              hSetBuffering h LineBuffering
              body h (hFlush h >> slurpDupFd dupFd)
    else do
      tmpDir <- getTemporaryDirectory
      bracket
        (openBinaryTempFile tmpDir "ghc-cw.buf")
        (\(p, h) -> tryIOError (hClose h) >> tryIOError (removeFile p))
        \(path, h) -> do
          hSetEncoding h utf8
          hSetBuffering h LineBuffering
          body h (hFlush h >> BS.readFile path)

-- | Provide isolated UTF-8 @stdout@ and @stderr@ 'Handle's backed by @memfd@
-- and return their captured bytes alongside the action result.
withCaptureHandles :: (Handle -> Handle -> IO a) -> IO (a, ByteString, ByteString)
withCaptureHandles action =
  withOneCaptureHandle \outH readOut ->
    withOneCaptureHandle \errH readErr -> do
      res <- action outH errH
      outBs <- readOut
      errBs <- readErr
      pure (res, outBs, errBs)
