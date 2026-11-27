-- | Bounded per-daemon reuse of stock-decoded interfaces.
module CliWorker.InterfaceCache (InterfaceCache, newInterfaceCache, reuseInterface) where

import Control.Concurrent.MVar (MVar, modifyMVar, modifyMVar_, newMVar)
import Control.Exception (evaluate)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.List (minimumBy)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Ord (comparing)
import GHC.Platform.Profile (Profile)
import GHC.Types.Name.Cache (NameCache (nsNames, nsUniqChar))
import GHC.Unit.Module (Module)
import GHC.Unit.Module.ModIface (ModIface, mi_module)
import System.FilePath (isAbsolute, (</>))

-- | Cache decoded interfaces that belong to this daemon's name cache.
data InterfaceCache = InterfaceCache !NameCache !(MVar Cache)

data Cache = Cache !Integer !Int !(Map FilePath Entry)

data Entry = Entry !Integer !Profile !Module !ByteString !ModIface

-- | Create an empty cache owned by the given name cache.
newInterfaceCache :: NameCache -> IO InterfaceCache
newInterfaceCache owner = InterfaceCache owner <$> newMVar (Cache 0 0 Map.empty)

{- Note [Check-only interface cache]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
GHC reads the file and checks the header before calling this hook. The
ByteString contains the bytes used by the stock decode action. A cache
hit compares those bytes directly. A file can change at the same path,
with the same size and timestamp. The next read still observes its new
bytes. GHC still does the module check and recompilation check.

Keep the cache in the daemon that owns the NameCache. The cache holds
ModIface values only. The external unit cache, finder, and home package
table stay request-local. Store at most 512 interfaces and 32 MiB of
input buffers. A decoded interface can retain additional heap data.
This is a bound on entries and input bytes.

Do stock decoding outside the lock. Concurrent misses can decode the
same file twice. Each request uses its own read buffer and no failed
decode adds an entry. An overlapping decode can replace a newer entry
for the path. The next lookup compares the new read's bytes again.
-}

-- | Reuse a stock decode when the name cache, profile, path, module and
-- file contents match. GHC has already checked the file header.
reuseInterface ::
  InterfaceCache ->
  FilePath ->
  Profile ->
  NameCache ->
  Module ->
  FilePath ->
  ByteString ->
  IO ModIface ->
  IO ModIface
reuseInterface (InterfaceCache owner lock) cwd profile names wanted path bytes decode
  | nsNames names /= nsNames owner || nsUniqChar names /= nsUniqChar owner = decode
  | size > maxBytes = decode
  | otherwise = do
      hit <- modifyMVar lock $ \cache@(Cache tick used entries) ->
        case Map.lookup key entries of
          Just (Entry _ oldProfile oldModule oldBytes iface)
            | oldProfile == profile && oldModule == wanted && oldBytes == bytes ->
                let next = tick + 1
                 in pure
                      (Cache next used (Map.insert key (Entry next profile wanted oldBytes iface) entries), Just iface)
          _ -> pure (cache, Nothing)
      case hit of
        Just iface -> pure iface
        Nothing -> do
          iface <- decode
          if mi_module iface == wanted
            then modifyMVar_ lock (evaluate . insertEntry key profile wanted bytes iface)
            else pure ()
          pure iface
  where
    size = BS.length bytes
    key
      | isAbsolute path = path
      | otherwise = cwd </> path

maxEntries, maxBytes :: Int
maxEntries = 512
maxBytes = 32 * 1024 * 1024

insertEntry :: FilePath -> Profile -> Module -> ByteString -> ModIface -> Cache -> Cache
insertEntry key profile names bytes iface (Cache tick used entries) =
  let oldBytes = maybe 0 entrySize (Map.lookup key entries)
      next = tick + 1
      entry = Entry next profile names bytes iface
   in trim (Cache next (used - oldBytes + BS.length bytes) (Map.insert key entry entries))
  where
    trim cache@(Cache lastUse size table)
      | size <= maxBytes && Map.size table <= maxEntries = cache
      | otherwise =
          let (oldKey, oldEntry) = minimumBy (comparing (entryTick . snd)) (Map.toList table)
           in trim (Cache lastUse (size - entrySize oldEntry) (Map.delete oldKey table))

entrySize :: Entry -> Int
entrySize (Entry _ _ _ bytes _) = BS.length bytes

entryTick :: Entry -> Integer
entryTick (Entry tick _ _ _ _) = tick
