{-# LANGUAGE CPP #-}

-- | Identify the executable code available to a fresh daemon.
module CliWorker.MappedAbi (mappedAbiFingerprint, mapsReplacedLibrary) where

import GHC.Utils.Fingerprint (Fingerprint)

#if defined(linux_HOST_OS)
import Control.Exception (bracket)
import Control.Monad (guard)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Maybe (MaybeT (..))
import Data.Bits ((.&.), shiftR)
import Data.ByteString.Char8 qualified as BS
import Data.Char (isAscii, isSpace)
import Data.Set qualified as Set
import GHC.Utils.Fingerprint (fingerprintString, getFileHash)
import Numeric (readHex)
import System.IO.Error (tryIOError)
import System.Posix.Files (
  deviceID, fileID, fileSize, getFdStatus, getFileStatus, isRegularFile,
  modificationTimeHiRes, statusChangeTimeHiRes,
 )
import System.Posix.IO (OpenFileFlags (nonBlock), OpenMode (ReadOnly), closeFd, defaultFileFlags, openFd)
#endif

-- | Hash the executable mappings. Return no identity when a mapping cannot be verified.
mappedAbiFingerprint :: IO (Maybe Fingerprint)
#if defined(linux_HOST_OS)
mappedAbiFingerprint = do
  result <- tryIOError $ runMaybeT do
    before <- MaybeT readMappings
    guard (not (Set.null before))
    digests <- traverse (MaybeT . hashMapping) (Set.toAscList before)
    after <- MaybeT readMappings
    guard (before == after)
    pure (fingerprintString (show digests))
  pure (either (const Nothing) id result)
#else
mappedAbiFingerprint = pure Nothing
#endif

-- | Check whether a library that this process opened is no longer at its path.
-- Linux marks the mapping of a file that was removed or replaced. The result
-- is 'Nothing' when the system does not give this information.
mapsReplacedLibrary :: IO (Maybe Bool)
#if defined(linux_HOST_OS)
mapsReplacedLibrary = do
  result <- tryIOError (BS.readFile "/proc/self/maps")
  pure (either (const Nothing) (Just . any replaced . BS.lines) result)
  where
    replaced line = BS.isInfixOf (BS.pack ".so") line && BS.isSuffixOf (BS.pack " (deleted)") line
#else
mapsReplacedLibrary = pure Nothing
#endif

#if defined(linux_HOST_OS)
type Mapping = (Integer, Integer, Integer, FilePath)

-- | Read the distinct files with executable mappings.
readMappings :: IO (Maybe (Set.Set Mapping))
readMappings = do
  contents <- BS.readFile "/proc/self/maps"
  pure (foldr insertMapping (Just Set.empty) (BS.lines contents))
  where
    insertMapping line rest = do
      let (fields, path) = readFields 5 line
      [_, permissions, _, device, inode] <- pure fields
      guard (BS.length permissions == 4)
      if BS.index permissions 2 /= 'x' || path == BS.pack "[vdso]" || path == BS.pack "[vsyscall]"
        then rest
        else do
          let (major, minor) = BS.break (== ':') device
          [(majorId, "")] <- pure (readHex (BS.unpack major))
          (':', minorText) <- BS.uncons minor
          [(minorId, "")] <- pure (readHex (BS.unpack minorText))
          (inodeId, end) <- BS.readInteger inode
          guard (inodeId > 0 && BS.null end)
          guard (BS.isPrefixOf (BS.pack "/") path && BS.all isAscii path)
          guard (not (BS.isSuffixOf (BS.pack " (deleted)") path))
          guard (not (BS.isInfixOf (BS.pack "\\012") path))
          Set.insert (majorId, minorId, inodeId, BS.unpack path) <$> rest

    readFields :: Int -> BS.ByteString -> ([BS.ByteString], BS.ByteString)
    readFields 0 rest = ([], BS.dropWhile isSpace rest)
    readFields n rest =
      let (field, remaining) = BS.break isSpace (BS.dropWhile isSpace rest)
          (fields, path) = readFields (n - 1) remaining
       in (field : fields, path)

-- | Read through a pinned descriptor and check the mapping and path before and after.
hashMapping :: Mapping -> IO (Maybe (FilePath, Fingerprint))
hashMapping (major, minor, inode, path) =
  bracket (openFd path ReadOnly defaultFileFlags {nonBlock = True}) closeFd $ \fd -> runMaybeT do
    let descriptor = "/proc/self/fd/" ++ show fd
    before <- liftIO (getFdStatus fd)
    guard (matches before)
    digest <- liftIO (getFileHash descriptor)
    after <- liftIO (getFdStatus fd)
    named <- liftIO (getFileStatus path)
    guard (stamp before == stamp after && stamp after == stamp named)
    pure (path, digest)
  where
    matches st =
      isRegularFile st && toInteger (fileID st) == inode
        && decodeDevice (toInteger (deviceID st)) == (major, minor)

    stamp st =
      (deviceID st, fileID st, fileSize st, modificationTimeHiRes st, statusChangeTimeHiRes st)

    -- Linux dev_t packs the high bits of each number separately.
    decodeDevice n =
      ( ((n `shiftR` 8) .&. 0xfff) + ((n `shiftR` 32) .&. 0xfffff000)
      , (n .&. 0xff) + ((n `shiftR` 12) .&. 0xffffff00)
      )
#endif
