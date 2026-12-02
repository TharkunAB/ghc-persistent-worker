{-# LANGUAGE CApiFFI #-}
{-# LANGUAGE CPP #-}

-- | Unix domain stream socket transport, advisory file locking, and pipe output capture.
--
-- This module uses GHC's @CApiFFI@ mechanism and the @unix@ boot package so that
-- @ghc-cli-worker@ requires zero C source files and zero Hackage dependencies.
module CliWorker.Socket (
  SocketFd (..),
  CompileRequest (..),
  CompileResponse (..),
  retryWithRealGhc,
  isCompileEnvKey,
  isRelevantEnvKey,
  ignoreSigPipe,
  withUnixListener,
  acceptClient,
  connectUnixMaybe,
  closeSocketFd,
  withExclusiveFlock,
  sendRequest,
  recvRequest,
  sendResponse,
  recvResponse,
  withCaptureHandles,
) where

import Control.Concurrent (forkIOWithUnmask)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, readMVar)
import Control.Exception (
  SomeException,
  bracket,
  mask,
  onException,
  throwIO,
  try,
 )
import Control.Monad (replicateM, unless, void, when)
import Data.Bits (shiftL, shiftR, (.&.), (.|.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Internal qualified as BSI
import Data.ByteString.Unsafe qualified as BSU
import Data.Char (ord)
import Data.Int (Int32)
import Data.List (isPrefixOf)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Word (Word16, Word32, Word8)
import Foreign.C.Error (
  eINTR,
  getErrno,
  throwErrno,
  throwErrnoIfMinus1Retry,
  throwErrnoIfMinus1Retry_,
 )
import Foreign.C.Types (CInt (..), CSize (..), CUInt (..))
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Marshal.Utils (copyBytes, fillBytes)
import Foreign.Ptr (Ptr, castPtr, nullPtr, plusPtr)
import Foreign.Storable (peekByteOff, pokeByteOff)
import GHC.IO.Encoding (utf8)
import System.Directory (removeFile)
import System.IO (
  BufferMode (LineBuffering),
  Handle,
  hClose,
  hSetBuffering,
  hSetEncoding,
 )
import System.IO.Error (tryIOError)
import System.Posix.IO (
  FdOption (CloseOnExec),
  OpenFileFlags (cloexec, creat),
  OpenMode (ReadWrite),
  closeFd,
  createPipe,
  defaultFileFlags,
  fdToHandle,
  openFd,
  setFdOption,
 )
import System.Posix.Signals (Handler (Ignore), installHandler, sigPIPE)
import System.Posix.Types (CSsize (..), Fd (..))

{- Note [Unix Domain Socket Framing and Portability]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Both Linux and macOS place 'sun_path' at byte offset 2 of 'struct sockaddr_un':
- Linux defines 'uint16_t sun_family' at offset 0 and 'char sun_path[108]' at offset 2
  (total size 110 bytes, maximum NUL-terminated path length 107 bytes).
- macOS/BSD defines 'uint8_t sun_len' at offset 0, 'uint8_t sun_family' at offset 1,
  and 'char sun_path[104]' at offset 2 (total size 106 bytes, maximum path 103 bytes).

'withSockAddrUn' populates this layout directly in Haskell via 'allocaBytes' and passes
an opaque pointer to the 'CApiFFI' wrappers for '<sys/socket.h>'. Every socket file
descriptor receives 'CloseOnExec' immediately after creation so child processes spawned
by GHC or 'ghc-shim' never inherit open IPC descriptors.
-}

-- | Raw POSIX file descriptor for a listening or connected Unix stream socket.
newtype SocketFd = SocketFd {unSocketFd :: CInt}
  deriving stock (Eq, Show)

-- | Decoded compilation request sent from @ghc-shim@ to @ghc-worker-daemon@.
data CompileRequest = CompileRequest
  { reqCwd :: !FilePath
  , reqArgs :: ![String]
  , reqEnv :: ![(String, String)]
  }
  deriving stock (Eq, Show)

-- | Encoded compilation result returned from @ghc-worker-daemon@ to @ghc-shim@.
data CompileResponse = CompileResponse
  { respExitCode :: !Int32
  , respStdout :: !ByteString
  , respStderr :: !ByteString
  }
  deriving stock (Eq, Show)

-- | Ask the shim to rerun the request with the real compiler. GHC process exit
-- codes are nonnegative. The wire format preserves signed 32-bit values.
retryWithRealGhc :: Int32
retryWithRealGhc = -1

foreign import capi unsafe "sys/socket.h value AF_UNIX"
  c_AF_UNIX :: CInt

foreign import capi unsafe "sys/socket.h value SOCK_STREAM"
  c_SOCK_STREAM :: CInt

foreign import capi safe "sys/socket.h socket"
  c_socket :: CInt -> CInt -> CInt -> IO CInt

foreign import capi safe "sys/socket.h bind"
  c_bind :: CInt -> Ptr () -> CUInt -> IO CInt

foreign import capi safe "sys/socket.h listen"
  c_listen :: CInt -> CInt -> IO CInt

foreign import capi safe "sys/socket.h accept"
  c_accept :: CInt -> Ptr () -> Ptr () -> IO CInt

foreign import capi safe "sys/socket.h connect"
  c_connect :: CInt -> Ptr () -> CUInt -> IO CInt

foreign import capi safe "sys/file.h flock"
  c_flock :: CInt -> CInt -> IO CInt

foreign import capi unsafe "sys/file.h value LOCK_EX"
  c_LOCK_EX :: CInt

foreign import capi unsafe "sys/file.h value LOCK_UN"
  c_LOCK_UN :: CInt

foreign import capi safe "unistd.h read"
  c_read :: CInt -> Ptr Word8 -> CSize -> IO CSsize

foreign import capi safe "unistd.h write"
  c_write :: CInt -> Ptr Word8 -> CSize -> IO CSsize

foreign import capi unsafe "unistd.h close"
  c_close :: CInt -> IO CInt

sockAddrUnSize :: Int
maxSunPathBytes :: Int
pokeSunHeader :: Ptr () -> IO ()
#if defined(darwin_HOST_OS)
sockAddrUnSize = 106
maxSunPathBytes = 103
pokeSunHeader ptr = do
  pokeByteOff @Word8 ptr 0 (fromIntegral sockAddrUnSize)
  pokeByteOff @Word8 ptr 1 (fromIntegral c_AF_UNIX)
#else
sockAddrUnSize = 110
maxSunPathBytes = 107
pokeSunHeader ptr =
  pokeByteOff @Word16 ptr 0 (fromIntegral c_AF_UNIX)
#endif

-- | Ignore @SIGPIPE@ so writes to disconnected sockets return @EPIPE@ cleanly.
ignoreSigPipe :: IO ()
ignoreSigPipe = void (installHandler sigPIPE Ignore Nothing)

-- | Marshal @sockPath@ into a stack-allocated @struct sockaddr_un@.
-- See Note [Unix Domain Socket Framing and Portability].
withSockAddrUn :: FilePath -> (Ptr () -> CUInt -> IO a) -> IO a
withSockAddrUn sockPath action = do
  let pathBs = encodeUtf8Lossless sockPath
      pathLen = BS.length pathBs
  when (pathLen == 0 || pathLen > maxSunPathBytes) do
    throwIO (userError ("CliWorker.Socket: invalid socket path length: " ++ sockPath))
  allocaBytes sockAddrUnSize \ptr -> do
    fillBytes ptr 0 sockAddrUnSize
    pokeSunHeader ptr
    BSU.unsafeUseAsCStringLen pathBs \(cstr, clen) ->
      copyBytes (ptr `plusPtr` 2) (castPtr cstr) clen
    action ptr (fromIntegral sockAddrUnSize)

openUnixStreamSocket :: IO CInt
openUnixStreamSocket = mask \_ -> do
  fd <- throwErrnoIfMinus1Retry "socket(AF_UNIX)" (c_socket c_AF_UNIX c_SOCK_STREAM 0)
  setFdOption (Fd fd) CloseOnExec True `onException` c_close fd
  pure fd

-- | Open an @AF_UNIX@ listener at @sockPath@ and unlink it on exit.
withUnixListener :: FilePath -> (SocketFd -> IO a) -> IO a
withUnixListener sockPath =
  bracket acquire release
  where
    acquire =
      withSockAddrUn sockPath \addrPtr addrLen -> mask \_ -> do
        fd <- openUnixStreamSocket
        ( do
            _ <- tryIOError (removeFile sockPath)
            throwErrnoIfMinus1Retry_ "bind(AF_UNIX)" (c_bind fd addrPtr addrLen)
            throwErrnoIfMinus1Retry_ "listen(AF_UNIX)" (c_listen fd 128)
          )
          `onException` c_close fd
        pure (SocketFd fd)

    release (SocketFd fd) = do
      _ <- c_close fd
      _ <- tryIOError (removeFile sockPath)
      pure ()

-- | Block until a client connects to the listener socket.
acceptClient :: SocketFd -> IO SocketFd
acceptClient (SocketFd lfd) = mask \_ -> do
  cfd <-
    throwErrnoIfMinus1Retry
      "accept(AF_UNIX)"
      (c_accept lfd nullPtr nullPtr)
  setFdOption (Fd cfd) CloseOnExec True `onException` c_close cfd
  pure (SocketFd cfd)

-- | Try to connect to a Unix domain stream socket. Return 'Nothing' when unavailable.
connectUnixMaybe :: FilePath -> IO (Maybe SocketFd)
connectUnixMaybe sockPath = do
  eRes <- try @SomeException $
    withSockAddrUn sockPath \addrPtr addrLen -> mask \_ -> do
      fd <- openUnixStreamSocket
      let tryConnect = do
            rc <- c_connect fd addrPtr addrLen
            if rc == 0
              then pure True
              else do
                err <- getErrno
                if err == eINTR
                  then tryConnect
                  else pure False
      ok <- tryConnect `onException` c_close fd
      if ok
        then pure (Just (SocketFd fd))
        else do
          _ <- c_close fd
          pure Nothing
  pure $ case eRes of
    Right mb -> mb
    Left _ -> Nothing

-- | Close a socket file descriptor.
closeSocketFd :: SocketFd -> IO ()
closeSocketFd (SocketFd fd) = do
  _ <- c_close fd
  pure ()

-- | Acquire an exclusive advisory @flock@ on @lockPath@ for the duration of @action@.
withExclusiveFlock :: FilePath -> IO a -> IO a
withExclusiveFlock lockPath action =
  bracket acquire release \_ -> action
  where
    openFlags = defaultFileFlags {creat = Just 0o600, cloexec = True}

    acquire = mask \_ -> do
      Fd rawFd <- openFd lockPath ReadWrite openFlags
      throwErrnoIfMinus1Retry_ "flock(LOCK_EX)" (c_flock rawFd c_LOCK_EX)
        `onException` c_close rawFd
      pure rawFd

    release rawFd = do
      _ <- c_flock rawFd c_LOCK_UN
      _ <- c_close rawFd
      pure ()

readExactPtr :: CInt -> Ptr Word8 -> Int -> IO ()
readExactPtr fd base total = go 0
  where
    go !off
      | off >= total = pure ()
      | otherwise = do
          let remBytes = fromIntegral (total - off) :: CSize
          n <- c_read fd (base `plusPtr` off) remBytes
          if n > 0
            then go (off + fromIntegral n)
            else
              if n == 0
                then throwIO (userError "CliWorker.Socket: unexpected EOF")
                else do
                  err <- getErrno
                  if err == eINTR
                    then go off
                    else throwErrno "CliWorker.Socket.read"

writeAllPtr :: CInt -> Ptr Word8 -> Int -> IO ()
writeAllPtr fd base total = go 0
  where
    go !off
      | off >= total = pure ()
      | otherwise = do
          let remBytes = fromIntegral (total - off) :: CSize
          n <- c_write fd (base `plusPtr` off) remBytes
          if n > 0
            then go (off + fromIntegral n)
            else
              if n == 0
                then throwIO (userError "CliWorker.Socket: zero-byte write")
                else do
                  err <- getErrno
                  if err == eINTR
                    then go off
                    else throwErrno "CliWorker.Socket.write"

readBytes :: SocketFd -> Int -> IO ByteString
readBytes _ 0 = pure BS.empty
readBytes (SocketFd fd) len
  | len < 0 = throwIO (userError "CliWorker.Socket: negative frame length")
  | otherwise = BSI.create len \ptr -> readExactPtr fd ptr len

readWord32BE :: SocketFd -> IO Word32
readWord32BE (SocketFd fd) =
  allocaBytes 4 \ptr -> do
    readExactPtr fd ptr 4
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
      BSU.unsafeUseAsCStringLen bs \(ptr, len) ->
        writeAllPtr fd (castPtr ptr) len

writeWord32BE :: SocketFd -> Word32 -> IO ()
writeWord32BE (SocketFd fd) w =
  allocaBytes 4 \ptr -> do
    pokeByteOff @Word8 ptr 0 (fromIntegral ((w `shiftR` 24) .&. 0xff))
    pokeByteOff @Word8 ptr 1 (fromIntegral ((w `shiftR` 16) .&. 0xff))
    pokeByteOff @Word8 ptr 2 (fromIntegral ((w `shiftR` 8) .&. 0xff))
    pokeByteOff @Word8 ptr 3 (fromIntegral (w .&. 0xff))
    writeAllPtr fd ptr 4

-- Encode a Haskell String to UTF-8 while mapping PEP-383 lone-byte surrogates
-- (U+DC80..U+DCFF) back to raw bytes 0x80..0xFF.
encodeUtf8Lossless :: String -> ByteString
encodeUtf8Lossless = BS.pack . concatMap encodeChar
  where
    encodeChar :: Char -> [Word8]
    encodeChar ch
      | cp < 0x80 =
          [fromIntegral cp]
      | cp >= 0xdc80 && cp <= 0xdcff =
          [fromIntegral (cp - 0xdc00)]
      | cp < 0x800 =
          [ fromIntegral (0xc0 .|. (cp `shiftR` 6))
          , fromIntegral (0x80 .|. (cp .&. 0x3f))
          ]
      | cp < 0x10000 =
          [ fromIntegral (0xe0 .|. (cp `shiftR` 12))
          , fromIntegral (0x80 .|. ((cp `shiftR` 6) .&. 0x3f))
          , fromIntegral (0x80 .|. (cp .&. 0x3f))
          ]
      | otherwise =
          [ fromIntegral (0xf0 .|. (cp `shiftR` 18))
          , fromIntegral (0x80 .|. ((cp `shiftR` 12) .&. 0x3f))
          , fromIntegral (0x80 .|. ((cp `shiftR` 6) .&. 0x3f))
          , fromIntegral (0x80 .|. (cp .&. 0x3f))
          ]
      where
        cp = ord ch

-- Decode UTF-8 sequences and preserve lone bytes in U+DC80..U+DCFF so arbitrary
-- POSIX file paths round-trip without throwing encoding exceptions.
decodeUtf8Lossless :: ByteString -> String
decodeUtf8Lossless = go . BS.unpack
  where
    go :: [Word8] -> String
    go = \case
      [] -> []
      b0 : rest
        | b0 < 0x80 -> toEnum (fromIntegral b0) : go rest
        | b0 >= 0xc2
        , b0 <= 0xdf
        , b1 : rest1 <- rest
        , isCont b1 ->
            let cp = ((fromIntegral b0 .&. 0x1f) `shiftL` 6) + (fromIntegral b1 .&. 0x3f)
             in toEnum cp : go rest1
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
            toEnum cp : go rest2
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
            toEnum cp : go rest3
        | otherwise ->
            toEnum (0xdc00 + fromIntegral b0) : go rest

    isCont :: Word8 -> Bool
    isCont b = (b .&. 0xc0) == 0x80

writeStringFrame :: SocketFd -> String -> IO ()
writeStringFrame sock s = do
  let bs = encodeUtf8Lossless s
  writeWord32BE sock (fromIntegral (BS.length bs))
  writeByteString sock bs

readStringFrame :: SocketFd -> IO String
readStringFrame sock = do
  len <- readWord32BE sock
  bs <- readBytes sock (fromIntegral len)
  pure (decodeUtf8Lossless bs)

splitEnvEntry :: String -> (String, String)
splitEnvEntry entry =
  case break (== '=') entry of
    (k, '=' : v) -> (k, v)
    (k, _) -> (k, "")

isRelevantEnvKey :: String -> Bool
isRelevantEnvKey key =
  Set.member key exactEnvKeys
    || "LC_" `isPrefixOf` key
    || "GHC_" `isPrefixOf` key

exactEnvKeys :: Set String
exactEnvKeys =
  Set.fromList
    [ "PATH"
    , "TMPDIR"
    , "TEMP"
    , "TMP"
    , "HOME"
    , "LANG"
    , "TERM"
    , "TZ"
    , "C_INCLUDE_PATH"
    , "CPLUS_INCLUDE_PATH"
    , "LIBRARY_PATH"
    , "LD_LIBRARY_PATH"
    , "CPATH"
    , "CC"
    , "CXX"
    , "NO_COLOR"
    ]

-- | Per-request shell, make, and queue variables change between invocations
-- without changing the daemon identity.
isCompileEnvKey :: String -> Bool
isCompileEnvKey key =
  isRelevantEnvKey key
    || "PUEUE_" `isPrefixOf` key
    || "CAPPED_" `isPrefixOf` key
    || key
      `elem` [ "PWD"
             , "OLDPWD"
             , "_"
             , "MAKELEVEL"
             , "MAKEFLAGS"
             , "MFLAGS"
             , "GNUMAKEFLAGS"
             , "INVOCATION_ID"
             , "SYSTEMD_EXEC_PID"
             , "HEAVY_PEAKS"
             , "SHLVL"
             , "CODEX_TOOL_CALL_ID"
             ]

-- | Write one framed 'CompileRequest' to a connected daemon socket.
sendRequest :: SocketFd -> CompileRequest -> IO ()
sendRequest sock CompileRequest {reqCwd, reqArgs, reqEnv} = do
  writeByteString sock (BS.pack [71, 72, 67, 87])
  writeWord32BE sock 1
  writeStringFrame sock reqCwd
  writeWord32BE sock (fromIntegral (length reqArgs))
  mapM_ (writeStringFrame sock) reqArgs
  writeWord32BE sock (fromIntegral (length reqEnv))
  mapM_ (\(k, v) -> writeStringFrame sock (k ++ "=" ++ v)) reqEnv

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

-- | Read one framed 'CompileResponse' from a connected daemon socket.
recvResponse :: SocketFd -> IO CompileResponse
recvResponse sock = do
  magic <- readBytes sock 4
  unless (magic == BS.pack [71, 72, 67, 82]) do
    throwIO (userError "CliWorker.Socket: invalid response magic")
  exitWord <- readWord32BE sock
  outLen <- fromIntegral <$> readWord32BE sock
  respStdout <- readBytes sock outLen
  errLen <- fromIntegral <$> readWord32BE sock
  respStderr <- readBytes sock errLen
  pure
    CompileResponse
      { respExitCode = fromIntegral exitWord
      , respStdout
      , respStderr
      }

withOnePipeCapture :: (Handle -> IO a) -> IO (a, ByteString)
withOnePipeCapture body = mask \restore -> do
  (readFd, writeFd) <- createPipe
  let closeBothRaw = do
        _ <- tryIOError (closeFd readFd)
        _ <- tryIOError (closeFd writeFd)
        pure ()
  ( do
      setFdOption readFd CloseOnExec True
      setFdOption writeFd CloseOnExec True
    )
    `onException` closeBothRaw
  readH <- fdToHandle readFd `onException` closeBothRaw
  writeH <-
    fdToHandle writeFd `onException` do
      void (tryIOError (hClose readH))
      void (tryIOError (closeFd writeFd))
  hSetEncoding writeH utf8
  hSetBuffering writeH LineBuffering
  doneVar <- newEmptyMVar
  _ <- forkIOWithUnmask \unmask -> do
    res <- try @SomeException (unmask (BS.hGetContents readH))
    _ <- tryIOError (hClose readH)
    putMVar doneVar res
  let closeWriterAndWait = do
        _ <- tryIOError (hClose writeH)
        readMVar doneVar
  result <-
    restore (body writeH) `onException` do
      _ <- closeWriterAndWait
      pure ()
  eBytes <- closeWriterAndWait
  bytes <- either throwIO pure eBytes
  pure (result, bytes)

-- | Provide isolated UTF-8 @stdout@ and @stderr@ 'Handle's backed by POSIX pipes
-- and return their captured bytes alongside the action result.
withCaptureHandles :: (Handle -> Handle -> IO a) -> IO (a, ByteString, ByteString)
withCaptureHandles action = do
  ((res, errBs), outBs) <-
    withOnePipeCapture \outH ->
      withOnePipeCapture \errH ->
        action outH errH
  pure (res, outBs, errBs)
