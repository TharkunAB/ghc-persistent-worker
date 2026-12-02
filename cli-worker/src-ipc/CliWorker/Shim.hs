{-# LANGUAGE CPP #-}

-- | Drop-in @ghc@ CLI front-end for @ghc-worker-daemon@.
--
-- @ghc-shim@ inspects command-line arguments (including @\@response@ files)
-- and forwards supported requests to the daemon.
module CliWorker.Shim (
  ClassifiedArgs (..),
  classifyGhcArgs,
  runShim,
) where

import CliWorker.Socket (
  CompileRequest (..),
  CompileResponse (..),
  SocketFd,
  closeSocketFd,
  connectUnixMaybe,
  ignoreSigPipe,
  isCompileEnvKey,
  isRelevantEnvKey,
  recvResponse,
  retryWithRealGhc,
  sendRequest,
  withExclusiveFlock,
 )
import Control.Applicative ((<|>))
import Control.Concurrent (threadDelay)
import Control.Exception (
  Exception (displayException),
  SomeAsyncException (..),
  SomeException,
  bracket,
  fromException,
  onException,
  throwIO,
  try,
 )
import Control.Monad (filterM, when)
import Data.Bits ((.|.))
import Data.ByteString qualified as BS
import Data.Char (isAlphaNum, isDigit, isSpace, isUpper)
import Data.List (dropWhileEnd, isPrefixOf, isSuffixOf, sort, stripPrefix)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Word (Word64)
import GHC.Fingerprint (
  Fingerprint (..),
  fingerprintFingerprints,
  fingerprintString,
 )
import Numeric (showHex)
import System.Directory (
  XdgDirectory (XdgData),
  canonicalizePath,
  createDirectoryIfMissing,
  doesDirectoryExist,
  doesFileExist,
  getAppUserDataDirectory,
  getCurrentDirectory,
  getHomeDirectory,
  getXdgDirectory,
 )
import System.Environment (
  getArgs,
  getEnvironment,
  getExecutablePath,
  lookupEnv,
 )
import System.Exit (ExitCode (..), exitWith)
import System.FilePath (isAbsolute, takeDirectory, takeExtension, (</>))
import System.IO (
  IOMode (AppendMode, ReadMode),
  hClose,
  hFlush,
  hPutStrLn,
  openFile,
  stderr,
  stdout,
 )
import System.IO.Error (tryIOError)
import System.Posix.Files (
  deviceID,
  fileID,
  fileSize,
  getFileStatus,
  modificationTimeHiRes,
  setFileMode,
  statusChangeTimeHiRes,
 )
import System.Posix.Process (executeFile)
import System.Posix.User (getEffectiveUserID)
import System.Process (
  CreateProcess (..),
  StdStream (UseHandle),
  createProcess,
  proc,
  readProcess,
 )
import Text.Read (readMaybe)

{- Note [Why ghc-shim Uses -rtsopts=ignoreAll]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Build tools such as Hadrian pass RTS options to GHC on the command line (for example,
'ghc -c Foo.hs +RTS -O64M -RTS'), and user shells or CI jobs often export 'GHCRTS'
(for example, 'GHCRTS=-N2').

GHC's RTS option modes behave differently on non-threaded executables:
- '-rtsopts=none' exits with code 1 whenever '+RTS' appears on the command line and
  emits a warning when 'GHCRTS' is set.
- '-rtsopts=ignore' ignores '+RTS' on the command line, but still parses 'GHCRTS'
  and aborts when 'GHCRTS' contains '-N'.
- '-rtsopts=ignoreAll' instructs GHC's C RTS startup code to ignore both 'GHCRTS' and
  '+RTS ... -RTS' completely.

Linking 'ghc-shim' single-threaded with '-O2 -rtsopts=ignoreAll' keeps process startup
near 1.5 ms while delivering every '+RTS ... -RTS' token verbatim to 'getArgs'.
Non-intercepted invocations forward those exact tokens to 'real_ghc' via 'executeFile'.
Intercepted '-c' invocations strip '+RTS ... -RTS' before sending flags to the already
running daemon.

A dependency scan can use Hadrian's exact RTS block. Use a separate socket
and pass that block when starting the daemon. The real RTS parses the
original command line before GHC expands response files. An RTS block in a
response file must go to real GHC.
-}

{- Note [Deterministic Worker Socket Keys]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Separate GHC versions, rebuilt Stage 1 trees, compilation ways ('-dynamic', '-prof'),
and package database stacks must never share a worker daemon. 'computeSocketKey' hashes
a 128-bit MD5 'Fingerprint' over:
1. Canonical path, high-resolution mtime, and file size of 'real_ghc'.
2. Canonical path, high-resolution mtime, and file size of 'ghc-worker-daemon'.
3. Effective GHC 'topdir' ('-B' flag, 'GHC_WORKER_LIBDIR', or '<shim>.libdir') and the
   stat of '<topdir>/package.conf.d/package.cache'.
4. Way bitmask and ordered package database operations.
5. The selected versioned user root, canonical explicit database paths in
   command-line order, and possible user database paths. The key includes
   directory and package.cache stamps. When a Stage0-static check disables
   the implicit global DB, the key still includes any explicit path to it.
6. The raw optional XDG_DATA_HOME value. The daemon inherits this variable
   and uses it for every request, including Template Haskell.

Package-path overrides and active package environments go to stock GHC.
-}

maxResponseDepth :: Int
maxResponseDepth = 16

-- | Result of classifying expanded GHC command-line arguments.
data ClassifiedArgs
  = PassthroughToRealGhc
  | InterceptSingleCompile
      { caDaemonArgs :: ![String]
      , caCliTopDir :: !(Maybe FilePath)
      , caPkgDbs :: ![FilePath]
      , caWayMask :: !Word64
      , caPkgDbFlagsMask :: !Word64
      }
  | InterceptMake
      { caDaemonArgs :: ![String]
      , caCliTopDir :: !(Maybe FilePath)
      , caPkgDbs :: ![FilePath]
      , caWayMask :: !Word64
      , caPkgDbFlagsMask :: !Word64
      }
  | InterceptDependencies
      { caDaemonArgs :: ![String]
      , caCliTopDir :: !(Maybe FilePath)
      , caPkgDbs :: ![FilePath]
      , caWayMask :: !Word64
      , caPkgDbFlagsMask :: !Word64
      }
  deriving stock (Eq, Show)

-- | GHC 10.1 supports dependency caching and check-only compilation.
supportsGhc10Modes :: Bool
#if __GLASGOW_HASKELL__ == 1001
supportsGhc10Modes = True
#else
supportsGhc10Modes = False
#endif

-- | The paired daemon links against the producing Stage0 API archive.
stage0StaticBuild :: Bool
#if defined(GHC_WORKER_STAGE0_STATIC)
stage0StaticBuild = True
#else
stage0StaticBuild = False
#endif

-- | Compilation modes handled by the worker.
data WorkerMode = NoMode | SingleCompile | MakeCompile | Dependencies
  deriving stock (Eq)

-- | Accept the RTS settings supported for this worker mode.
workerRtsArgs :: ClassifiedArgs -> [String] -> Maybe [String]
workerRtsArgs mode args = case block of
  [] -> Just []
  "+RTS" : "-O64M" : "-RTS" : rest
    | not (any isRtsMarker rest) -> Just ["+RTS", "-O64M", "-RTS"]
  "+RTS" : "-O64M" : "-A64m" : "-RTS" : rest
    | InterceptSingleCompile {} <- mode
    , "--" `notElem` before
    , not (any isRtsMarker rest) ->
        Just ["+RTS", "-O64M", "-A64m", "-RTS"]
  _ -> Nothing
  where
    (before, block) = break isRtsMarker args
    isRtsMarker arg = arg == "+RTS" || arg == "-RTS" || arg == "--RTS"

-- | Entry point for the @ghc-shim@ executable.
runShim :: IO ()
runShim = do
  ignoreSigPipe
  rawArgs <- getArgs
  selfExe <- resolveSelfExe
  realGhc <- resolveRealGhc selfExe
  realGhcCanon <- canonicalizeOrKeep realGhc
  selfCanon <- canonicalizeOrKeep selfExe
  when (realGhcCanon == selfCanon) do
    hPutStrLn stderr ("ghc-shim: real_ghc points to ghc-shim itself (" ++ selfCanon ++ ")")
    exitWith (ExitFailure 2)

  checkOnly <- (== Just "1") <$> lookupEnv "GHC_WORKER_CHECK_ONLY"
  resident <- (not checkOnly &&) . (== Just "1") <$> lookupEnv "GHC_WORKER_RESIDENT_COMPILE"
  makeSlots <- fmap (>>= readMaybe @Int) (lookupEnv "GHC_WORKER_MAKE")
  expanded <- expandArgs rawArgs 0
  (classified, daemonRtsArgs) <- case expanded of
    Nothing -> execRealGhc realGhc rawArgs
    Just args -> do
      let mode = classifyGhcArgs args
      case mode of
        PassthroughToRealGhc -> execRealGhc realGhc rawArgs
        InterceptMake {}
          | not (maybe False (\n -> n >= 1 && n <= 16) makeSlots) -> execRealGhc realGhc rawArgs
        InterceptSingleCompile {} | not (checkOnly || resident) -> pure (mode, [])
        _ -> do
          rtsEnv <- lookupEnv "GHCRTS"
          case workerRtsArgs mode rawArgs of
            Just rtsArgs
              | workerRtsArgs mode args == Just rtsArgs
              , maybe True null rtsEnv ->
                  pure (mode, rtsArgs)
            _ -> execRealGhc realGhc rawArgs

  (isScan, isMake, daemonArgs, topDirFlag, packageDbs, wayMask, dbMask) <- case classified of
    PassthroughToRealGhc -> execRealGhc realGhc rawArgs
    InterceptSingleCompile {..} ->
      pure (False, False, caDaemonArgs, caCliTopDir, caPkgDbs, caWayMask, caPkgDbFlagsMask)
    InterceptMake {..} ->
      pure (False, True, caDaemonArgs, caCliTopDir, caPkgDbs, caWayMask, caPkgDbFlagsMask)
    InterceptDependencies {..} ->
      pure (True, False, caDaemonArgs, caCliTopDir, caPkgDbs, caWayMask, caPkgDbFlagsMask)
  depsOnly <- (== Just "1") <$> lookupEnv "GHC_WORKER_DEPS_ONLY"
  when (not isScan && (depsOnly || ((checkOnly || resident) && not supportsGhc10Modes))) $
    execRealGhc realGhc rawArgs
  eCwd <- tryIOError getCurrentDirectory
  cwd <- case eCwd of
    Left _ -> execRealGhc realGhc rawArgs
    Right d -> pure d

  fullEnv <- getEnvironment
  when (not isScan && lookup "GHCRTS" fullEnv /= Nothing) $
    execRealGhc realGhc rawArgs
  let (dbOps, userDb, packageEnvironment) = packageInputs daemonArgs
      selectedEnv = case packageEnvironment of
        Just selected -> Just selected
        Nothing -> lookup "GHC_ENVIRONMENT" fullEnv
  daemonBin <- resolveDaemonBin selfExe
  let inactiveGlobal =
        stage0StaticBuild
          && not isMake
          && checkOnly
          && daemonBin == (takeDirectory selfExe </> "ghc-worker-daemon")
          && lookup "GHC_WORKER_DAEMON" fullEnv == Nothing
          && not userDb
          && selectedEnv == Just "-"
          && "-no-global-package-db" `elem` dbOps
          && "-global-package-db" `notElem` dbOps
  (userRoot, watchedDbs) <-
    if isScan
      then pure (Nothing, [])
      else do
        let customTool = any (\name -> lookup name fullEnv /= Nothing) ["GHC_WORKER_REAL_GHC", "GHC_WORKER_LIBDIR"]
        when (customTool || topDirFlag /= Nothing) (execRealGhc realGhc rawArgs)
        mbGlobalDb <- readFirstLine (selfExe ++ ".global-package-db")
        globalDb <- case mbGlobalDb of
          Just path | isAbsolute path -> pure path
          _ -> execRealGhc realGhc rawArgs
        packagePath <-
          compileUserDbs
            selfExe
            cwd
            selectedEnv
            userDb
            (customTool || topDirFlag /= Nothing)
            (lookup "GHC_PACKAGE_PATH" fullEnv /= Nothing)
        (root, userDbs) <- maybe (execRealGhc realGhc rawArgs) pure packagePath
        -- Hadrian recaches the installed global DB after linking its library.
        -- A Stage0 check with that DB disabled uses only its explicit DBs.
        -- Those still contribute to the key, even when a path names globalDb.
        pure (root, [globalDb | not inactiveGlobal] ++ userDbs)

  daemonCanon <- canonicalizeOrKeep daemonBin
  configuredTopDir <- resolveConfiguredTopDir selfExe topDirFlag
  mbConfiguredTopDir <- traverse canonicalizeOrKeep configuredTopDir
  sockDir <- resolveSocketDir
  baseKey <-
    computeSocketKey
      realGhcCanon
      daemonCanon
      mbConfiguredTopDir
      wayMask
      dbMask
      dbOps
      userRoot
      (lookup "XDG_DATA_HOME" fullEnv)
      (packageDbs ++ watchedDbs)
  -- A scan daemon inherits its request environment. Keep its package lookup,
  -- preprocessor and working directory separate from concurrent -c jobs.
  let Fingerprint laneHash _ = fingerprintString (show (cwd, daemonArgs))
      sockKey
        | isScan =
            show
              ( fingerprintString
                  (show (baseKey, cwd, sort (filter (scanEnvironmentKey . fst) fullEnv), packageDbs, daemonRtsArgs))
              )
        | isMake, Just slots <- makeSlots =
            -- Different test directories can compile at once in different daemons.
            -- Keep custom package-db builds on a single lane so short-lived
            -- temporary databases do not fan out across all slots.
            let lane = if null packageDbs then laneHash `rem` fromIntegral slots else 0
                inherited = sort (filter (compileInheritedEnvKey . fst) fullEnv)
             in show (fingerprintString (show (baseKey, "make", lane, inherited, daemonRtsArgs)))
        | otherwise =
            show
              ( fingerprintString
                  (show (baseKey, resident, sort (filter (compileInheritedEnvKey . fst) fullEnv),
                         daemonRtsArgs))
              )
      sockPath = sockDir </> (sockKey ++ ".sock")

  idleTimeout <- lookupNonEmptyEnv "GHC_WORKER_IDLE_TIMEOUT" "120"
  maxRequests <- lookupNonEmptyEnv "GHC_WORKER_MAX_REQUESTS" "150"
  maxRssMb <- lookupNonEmptyEnv "GHC_WORKER_MAX_RSS_MB" "1024"
  mbMaxHeap <- lookupEnv "GHC_WORKER_MAX_HEAP"
  let maxHeapRts = case mbMaxHeap of
        Just v | not (null v) -> ["+RTS", "-M" ++ v, "-RTS"]
        _ -> []
      spawnRtsArgs = daemonRtsArgs ++ maxHeapRts
  isStrict <- (== Just "1") <$> lookupEnv "GHC_WORKER_STRICT"

  let requestEnv
        | isScan = filter (isRelevantEnvKey . fst) fullEnv
        | otherwise = sort (filter (isCompileEnvKey . fst) fullEnv)
      req =
        CompileRequest
          { reqCwd = cwd
          , reqArgs = daemonArgs
          , reqEnv = requestEnv
          }
      spawnAndConnect = do
        effectiveTopDir <- case mbConfiguredTopDir of
          Just td -> pure (Just td)
          Nothing -> queryLibDirFromGhc realGhc
        connectOrSpawnDaemon
          sockDir
          sockPath
          daemonCanon
          effectiveTopDir
          idleTimeout
          maxRequests
          maxRssMb
          spawnRtsArgs
      sendOnSock s =
        ( try @SomeException do
            sendRequest s req
            recvResponse s
        )
          `finallyClose` s

  mbSock0 <- connectUnixMaybe sockPath
  eResp <- case mbSock0 of
    Just s0 -> do
      r0 <- sendOnSock s0
      case r0 of
        Left ex
          | Just (SomeAsyncException _) <- fromException ex -> throwIO ex
          -- Retry once if an existing daemon exited cleanly during recycling
          -- right as we connected.
          | otherwise -> do
              mbSock1 <- spawnAndConnect
              case mbSock1 of
                Just s1 -> sendOnSock s1
                Nothing
                  | isStrict -> do
                      hPutStrLn stderr ("ghc-shim: failed to connect/spawn daemon at " ++ sockPath)
                      exitWith (ExitFailure 2)
                  | otherwise ->
                      execRealGhc realGhc rawArgs
        Right resp -> pure (Right resp)
    Nothing -> do
      mbSock1 <- spawnAndConnect
      case mbSock1 of
        Just s1 -> sendOnSock s1
        Nothing
          | isStrict -> do
              hPutStrLn stderr ("ghc-shim: failed to connect/spawn daemon at " ++ sockPath)
              exitWith (ExitFailure 2)
          | otherwise ->
              execRealGhc realGhc rawArgs

  case eResp of
    Left ex
      | Just (SomeAsyncException _) <- fromException ex -> throwIO ex
      | isStrict || isMake || (resident && not isScan) -> do
          hPutStrLn stderr ("ghc-shim: daemon IPC error: " ++ displayException ex)
          exitWith (ExitFailure 2)
      | otherwise ->
          execRealGhc realGhc rawArgs
    Right CompileResponse {respExitCode, respStderr}
      | isScan && respExitCode == retryWithRealGhc -> do
          trace <- lookupEnv "GHC_WORKER_TRACE_DEPS"
          when (trace == Just "1") do
            hPutStrLn stderr "ghc-worker-deps: bypass"
            unlessBSNull respStderr (BS.hPut stderr)
          execRealGhc realGhc rawArgs
    Right CompileResponse {respExitCode}
      | (checkOnly || resident || isMake) && not isScan && respExitCode == retryWithRealGhc ->
          execRealGhc realGhc rawArgs
    Right CompileResponse {respExitCode, respStdout, respStderr} -> do
      unlessBSNull respStdout \bs -> BS.hPut stdout bs >> hFlush stdout
      unlessBSNull respStderr \bs -> BS.hPut stderr bs >> hFlush stderr
      if respExitCode == 0
        then exitWith ExitSuccess
        else exitWith (ExitFailure (fromIntegral respExitCode))
  where
    unlessBSNull bs act
      | BS.null bs = pure ()
      | otherwise = act bs

    finallyClose io sock = do
      r <- io `onException` closeSocketFd sock
      closeSocketFd sock
      pure r

resolveSelfExe :: IO FilePath
resolveSelfExe = do
  ePath <- tryIOError getExecutablePath
  pure (either (const "ghc-shim") id ePath)

readFirstLine :: FilePath -> IO (Maybe String)
readFirstLine path = do
  exists <- doesFileExist path
  if not exists
    then pure Nothing
    else do
      eContent <- tryIOError (readFile path)
      pure $ case eContent of
        Left _ -> Nothing
        Right content ->
          case lines content of
            [] -> Nothing
            first : _ ->
              let trimmed = reverse (dropWhile (`elem` ['\r', '\n']) (reverse first))
               in if null trimmed then Nothing else Just trimmed

lookupNonEmptyEnv :: String -> String -> IO String
lookupNonEmptyEnv key fallback = do
  mb <- lookupEnv key
  pure $ case mb of
    Just v | not (null v) -> v
    _ -> fallback

resolveRealGhc :: FilePath -> IO FilePath
resolveRealGhc selfExe = do
  mbEnv <- lookupEnv "GHC_WORKER_REAL_GHC"
  case mbEnv of
    Just p | not (null p) -> pure p
    _ -> do
      let cfgPath = selfExe ++ ".real-ghc"
      mbCfg <- readFirstLine cfgPath
      case mbCfg of
        Just p -> pure p
        Nothing -> do
          hPutStrLn stderr ("ghc-shim: missing GHC_WORKER_REAL_GHC or " ++ cfgPath)
          exitWith (ExitFailure 2)

resolveDaemonBin :: FilePath -> IO FilePath
resolveDaemonBin selfExe = do
  mbEnv <- lookupEnv "GHC_WORKER_DAEMON"
  case mbEnv of
    Just p | not (null p) -> pure p
    _ -> do
      mbCfg <- readFirstLine (selfExe ++ ".daemon")
      case mbCfg of
        Just p -> pure p
        Nothing -> pure (takeDirectory selfExe </> "ghc-worker-daemon")

resolveConfiguredTopDir :: FilePath -> Maybe FilePath -> IO (Maybe FilePath)
resolveConfiguredTopDir _ (Just cliTop) = pure (Just cliTop)
resolveConfiguredTopDir selfExe Nothing = do
  mbEnv <- lookupEnv "GHC_WORKER_LIBDIR"
  case mbEnv of
    Just p | not (null p) -> pure (Just p)
    _ -> readFirstLine (selfExe ++ ".libdir")

resolveSocketDir :: IO FilePath
resolveSocketDir = do
  mbEnv <- lookupEnv "GHC_WORKER_SOCKET_DIR"
  case mbEnv of
    Just d | not (null d) -> pure d
    _ -> do
      uid <- getEffectiveUserID
      pure ("/tmp/ghc-cli-worker-" ++ show uid)

canonicalizeOrKeep :: FilePath -> IO FilePath
canonicalizeOrKeep path = do
  eCanon <- tryIOError (canonicalizePath path)
  pure (either (const path) id eCanon)

execRealGhc :: FilePath -> [String] -> IO a
execRealGhc realGhc rawArgs = do
  eErr <- tryIOError (executeFile realGhc False rawArgs Nothing)
  case eErr of
    Left err -> do
      hPutStrLn stderr ("ghc-shim: execv(" ++ realGhc ++ ") failed: " ++ displayException err)
      exitWith (ExitFailure 127)
    Right never -> pure never

-- Expand '@response' arguments using GHC.ResponseFile quoting rules.
expandArgs :: [String] -> Int -> IO (Maybe [String])
expandArgs args0 depth
  | not (any isResponseArg args0) = pure (Just args0)
  | depth > maxResponseDepth = pure Nothing
  | otherwise = go args0 []
  where
    isResponseArg ('@' : _ : _) = True
    isResponseArg _ = False

    go [] acc = pure (Just (reverse acc))
    go (a : rest) acc =
      case a of
        '@' : path
          | not (null path) ->
              if depth >= maxResponseDepth
                then pure Nothing
                else do
                  eContent <- tryIOError (readFile path)
                  case eContent of
                    Left _ -> pure Nothing
                    Right content -> do
                      let tokens = tokenizeResponseFile content
                      mbNested <- expandArgs tokens (depth + 1)
                      case mbNested of
                        Nothing -> pure Nothing
                        Just expanded -> go rest (reverse expanded ++ acc)
        _ -> go rest (a : acc)

tokenizeResponseFile :: String -> [String]
tokenizeResponseFile = skipSpaces
  where
    skipSpaces s =
      case dropWhile isSpace s of
        [] -> []
        s' -> readToken s' Nothing []

    readToken [] _ cur = [reverse cur]
    readToken (c : cs) (Just q) cur
      | c == '\\'
      , next : rest <- cs =
          readToken rest (Just q) (next : cur)
      | c == q =
          readToken cs Nothing cur
      | otherwise =
          readToken cs (Just q) (c : cur)
    readToken (c : cs) Nothing cur
      | isSpace c =
          reverse cur : skipSpaces cs
      | c == '\'' || c == '"' =
          readToken cs (Just c) cur
      | c == '\\'
      , next : rest <- cs =
          readToken rest Nothing (next : cur)
      | otherwise =
          readToken cs Nothing (c : cur)

-- | Classify expanded GHC arguments and identify inputs to the daemon.
classifyGhcArgs :: [String] -> ClassifiedArgs
classifyGhcArgs =
  step False False NoMode Nothing 0 0 [] [] []
  where
    step ::
      Bool ->
      Bool ->
      WorkerMode ->
      Maybe FilePath ->
      Word64 ->
      Word64 ->
      [String] ->
      [FilePath] ->
      [FilePath] ->
      [String] ->
      ClassifiedArgs
    step inRts noMoreRts mode mbTop wayMask dbMask revDaemon revDbs inputs = \case
      []
        | mode == SingleCompile
        , not (any unsupportedCompiledPackageFlag revDaemon)
        , [singleInput] <- inputs
        , isHaskellSource singleInput ->
            InterceptSingleCompile
              { caDaemonArgs = reverse revDaemon
              , caCliTopDir = mbTop
              , caPkgDbs = reverse revDbs
              , caWayMask = wayMask
              , caPkgDbFlagsMask = dbMask
              }
        | mode == MakeCompile
        , "-v0" `elem` revDaemon
        , not (any isParallelMakeFlag revDaemon)
        , not (any unsupportedCompiledPackageFlag revDaemon)
        , not (null inputs)
        , all isMakeTarget inputs ->
            InterceptMake ("--make" : reverse revDaemon) mbTop (reverse revDbs) wayMask dbMask
        | mode == Dependencies
        , not (null inputs)
        , all isHaskellSource inputs ->
            InterceptDependencies ("-M" : reverse revDaemon) mbTop (reverse revDbs) wayMask dbMask
        | otherwise ->
            PassthroughToRealGhc
      arg : rest
        | inRts ->
            if arg == "-RTS"
              then step False noMoreRts mode mbTop wayMask dbMask revDaemon revDbs inputs rest
              else step True noMoreRts mode mbTop wayMask dbMask revDaemon revDbs inputs rest
        | not noMoreRts && arg == "--RTS" ->
            step False True mode mbTop wayMask dbMask revDaemon revDbs inputs rest
        | not noMoreRts && arg == "+RTS" ->
            step True False mode mbTop wayMask dbMask revDaemon revDbs inputs rest
        | arg == "--" ->
            let allInputs = reverse inputs ++ filter (not . null) rest
             in if mode == SingleCompile
                  && not (any unsupportedCompiledPackageFlag revDaemon)
                  && length allInputs == 1
                  && all isHaskellSource allInputs
                  then
                    InterceptSingleCompile
                      { caDaemonArgs = reverse revDaemon ++ ("--" : rest)
                      , caCliTopDir = mbTop
                      , caPkgDbs = reverse revDbs
                      , caWayMask = wayMask
                      , caPkgDbFlagsMask = dbMask
                      }
                  else PassthroughToRealGhc
        | "-B" `isPrefixOf` arg && length arg > 2 ->
            step
              False
              noMoreRts
              mode
              (Just (drop 2 arg))
              wayMask
              dbMask
              revDaemon
              revDbs
              inputs
              rest
        | arg == "-M" && mode == NoMode && supportsGhc10Modes ->
            step False noMoreRts Dependencies mbTop wayMask dbMask revDaemon revDbs inputs rest
        | arg == "--make" && mode == NoMode && supportsGhc10Modes ->
            step False noMoreRts MakeCompile mbTop wayMask dbMask revDaemon revDbs inputs rest
        | isForbiddenFlag arg ->
            PassthroughToRealGhc
        | arg == "-c" && mode /= NoMode && mode /= SingleCompile ->
            PassthroughToRealGhc
        | arg == "-c" ->
            step
              False
              noMoreRts
              SingleCompile
              mbTop
              wayMask
              dbMask
              (arg : revDaemon)
              revDbs
              inputs
              rest
        | arg == "-prof" ->
            step
              False
              noMoreRts
              mode
              mbTop
              (wayMask .|. 1)
              dbMask
              (arg : revDaemon)
              revDbs
              inputs
              rest
        | arg == "-dynamic" ->
            step
              False
              noMoreRts
              mode
              mbTop
              (wayMask .|. 2)
              dbMask
              (arg : revDaemon)
              revDbs
              inputs
              rest
        | arg == "-static" ->
            step
              False
              noMoreRts
              mode
              mbTop
              (wayMask .|. 4)
              dbMask
              (arg : revDaemon)
              revDbs
              inputs
              rest
        | arg == "-dynamic-too" ->
            step
              False
              noMoreRts
              mode
              mbTop
              (wayMask .|. 8)
              dbMask
              (arg : revDaemon)
              revDbs
              inputs
              rest
        | arg == "-clear-package-db" ->
            step
              False
              noMoreRts
              mode
              mbTop
              wayMask
              (dbMask .|. 1)
              (arg : revDaemon)
              revDbs
              inputs
              rest
        | arg == "-no-global-package-db" ->
            step
              False
              noMoreRts
              mode
              mbTop
              wayMask
              (dbMask .|. 2)
              (arg : revDaemon)
              revDbs
              inputs
              rest
        | arg == "-no-user-package-db" ->
            step
              False
              noMoreRts
              mode
              mbTop
              wayMask
              (dbMask .|. 4)
              (arg : revDaemon)
              revDbs
              inputs
              rest
        | arg == "-package-db" || arg == "-package-conf"
        , db : rest1 <- rest ->
            step
              False
              noMoreRts
              mode
              mbTop
              wayMask
              dbMask
              (db : arg : revDaemon)
              (db : revDbs)
              inputs
              rest1
        | Just db <- joinedPackageValue "-package-db" arg <|> joinedPackageValue "-package-conf" arg ->
            step
              False
              noMoreRts
              mode
              mbTop
              wayMask
              dbMask
              (arg : revDaemon)
              (db : revDbs)
              inputs
              rest
        | Set.member arg sepFlags ->
            case rest of
              val : rest1 ->
                step
                  False
                  noMoreRts
                  mode
                  mbTop
                  wayMask
                  dbMask
                  (val : arg : revDaemon)
                  revDbs
                  inputs
                  rest1
              [] ->
                PassthroughToRealGhc
        | "-" `isPrefixOf` arg && arg /= "-" ->
            step
              False
              noMoreRts
              mode
              mbTop
              wayMask
              dbMask
              (arg : revDaemon)
              revDbs
              inputs
              rest
        | otherwise ->
            step False noMoreRts mode mbTop wayMask dbMask (arg : revDaemon) revDbs (arg : inputs) rest

-- | Match the equals and joined-space forms while retaining the original argv.
-- GHC trims the flag suffix before removing an optional equals sign.
joinedPackageValue :: String -> String -> Maybe String
joinedPackageValue flag arg = do
  suffix <- stripPrefix flag arg
  case suffix of
    first : _
      | first == '=' || isSpace first ->
          case dropWhileEnd isSpace (dropWhile isSpace suffix) of
            "" -> Nothing
            "=" -> Nothing
            '=' : value -> Just value
            value -> Just value
    _ -> Nothing

-- | Delegate other attached package arguments when the compile key cannot
-- identify the database they select. The scan validates its own inputs.
unsupportedCompiledPackageFlag :: String -> Bool
unsupportedCompiledPackageFlag arg =
  any unsupported ["-package-db", "-package-conf", "-package-env"]
  where
    unsupported flag = flag `isPrefixOf` arg && arg /= flag && joinedPackageValue flag arg == Nothing

isHaskellSource :: FilePath -> Bool
isHaskellSource path =
  ".hs" `isSuffixOf` path
    || ".lhs" `isSuffixOf` path
    || ".hs-boot" `isSuffixOf` path
    || ".lhs-boot" `isSuffixOf` path

-- | Detect '-j' or '-jN' (for N /= 1) so parallel multi-module builds keep
-- stock GHC's full multi-capability parallelism instead of one worker daemon.
isParallelMakeFlag :: String -> Bool
isParallelMakeFlag "-j" = True
isParallelMakeFlag ('-' : 'j' : n) = not (null n) && n /= "1" && all isDigit n
isParallelMakeFlag _ = False

-- | Accept Haskell files, file stems, and module names in make mode.
isMakeTarget :: String -> Bool
isMakeTarget arg = ".hs" `isSuffixOf` arg || null (takeExtension arg) || moduleName arg
  where
    moduleName (c : cs) = isUpper c && component cs
    moduleName [] = False
    component [] = True
    component ('.' : cs) = moduleName cs
    component (c : cs) = (isAlphaNum c || c == '_' || c == '\'') && component cs

isForbiddenFlag :: String -> Bool
isForbiddenFlag arg =
  Set.member arg exactForbiddenFlags
    || "--print-" `isPrefixOf` arg
    || "--supported-" `isPrefixOf` arg
    || "--show-" `isPrefixOf` arg
    || "-dinitial-unique" `isPrefixOf` arg
    || "-dunique-increment" `isPrefixOf` arg

exactForbiddenFlags :: Set String
exactForbiddenFlags =
  Set.fromList
    [ "--make"
    , "--interactive"
    , "--run"
    , "-e"
    , "-M"
    , "-E"
    , "-C"
    , "-S"
    , "-V"
    , "-?"
    , "--help"
    , "--version"
    , "--numeric-version"
    , "--info"
    , "--show-iface"
    , "--show-byte-code"
    , "--show-options"
    , "--show-packages"
    , "--abi-hash"
    , "--frontend"
    , "--backpack"
    , "-fexternal-interpreter"
    , "-unit"
    , "-x"
    ]

sepFlags :: Set String
sepFlags =
  Set.fromList
    [ "-o"
    , "-dyno"
    , "-ohi"
    , "-dynohi"
    , "-odir"
    , "-hidir"
    , "-hiedir"
    , "-gbcdir"
    , "-stubdir"
    , "-dumpdir"
    , "-tmpdir"
    , "-outputdir"
    , "-hpcdir"
    , "-osuf"
    , "-dynosuf"
    , "-hcsuf"
    , "-hisuf"
    , "-dynhisuf"
    , "-hiesuf"
    , "-gbcsuf"
    , "-ddump-file-prefix"
    , "-package"
    , "-package-id"
    , "-package-db"
    , "-package-conf"
    , "-package-env"
    , "-package-name"
    , "-this-unit-id"
    , "-this-package-name"
    , "-unit-id"
    , "-base-unit-id"
    , "-this-component-id"
    , "-instantiated-with"
    , "-hide-package"
    , "-ignore-package"
    , "-trust"
    , "-distrust"
    , "-syslib"
    , "-plugin-package"
    , "-plugin-package-id"
    , "-hidden-module"
    , "-reexported-module"
    , "-working-dir"
    , "-main-is"
    , "-fplugin"
    , "-fplugin-opt"
    , "-fplugin-library"
    , "-ffrontend-opt"
    , "-drule-check"
    , "-dunfolding-report-prefix"
    , "-pgmL"
    , "-pgmP"
    , "-pgmJSP"
    , "-pgmCmmP"
    , "-pgmF"
    , "-pgmc"
    , "-pgmcxx"
    , "-pgms"
    , "-pgma"
    , "-pgml"
    , "-pgmlm"
    , "-pgmdll"
    , "-pgmi"
    , "-pgmwindres"
    , "-pgmlibtool"
    , "-pgmar"
    , "-pgmotool"
    , "-pgminstall_name_tool"
    , "-pgmranlib"
    , "-pgmlo"
    , "-pgmlc"
    , "-pgmlas"
    , "-optL"
    , "-optP"
    , "-optJSP"
    , "-optCmmP"
    , "-optF"
    , "-optc"
    , "-optcxx"
    , "-opta"
    , "-optl"
    , "-optlm"
    , "-opti"
    , "-optwindres"
    , "-optlo"
    , "-optlc"
    , "-optlas"
    , "-dep-suffix"
    , "-dep-makefile"
    , "-exclude-module"
    , "-dynload"
    , "-dylib-install-name"
    , "-framework"
    , "-framework-path"
    , "-l"
    , "-H"
    , "-jsem"
    , "-with-rtsopts"
    , "-ghcversion-file"
    , "-haddock-opts"
    , "-ghci-script"
    , "-interactive-print"
    , "-fghci-browser-host"
    , "-fghci-browser-assets-dir"
    , "-fghci-browser-puppeteer-launch-opts"
    , "-fghci-browser-playwright-browser-type"
    , "-fghci-browser-playwright-launch-opts"
    , "-fprof-caller-cc-filters"
    ]

-- | Keep the compilation environment stable across queued jobs. Job IDs and
-- client controls select the queue, resource scope, or tracing.
scanEnvironmentKey :: String -> Bool
scanEnvironmentKey key =
  not ("PUEUE_" `isPrefixOf` key)
    && not ("CAPPED_" `isPrefixOf` key)
    && key
      `notElem` [ "_"
                , "PWD"
                , "OLDPWD"
                , "SHLVL"
                , "MAKELEVEL"
                , "MAKEFLAGS"
                , "MFLAGS"
                , "GNUMAKEFLAGS"
                , "INVOCATION_ID"
                , "SYSTEMD_EXEC_PID"
                , "HEAVY_PEAKS"
                , "GHC_WORKER_TRACE_DEPS"
                , "GHC_WORKER_STRICT"
                , "GHC_WORKER_IDLE_TIMEOUT"
                , "GHC_WORKER_MAX_REQUESTS"
                , "GHC_WORKER_MAX_RSS_MB"
                , "GHC_WORKER_MAX_HEAP"
                , "GHC_WORKER_DEPS_ONLY"
                , "GHC_WORKER_CHECK_ONLY"
                , "GHC_WORKER_RESIDENT_COMPILE"
                , "GHC_WORKER_MAKE"
                ]

-- | The loader and locale can consume these values before the daemon accepts
-- requests. Keep them stable for the lifetime of a compile daemon.
compileInheritedEnvKey :: String -> Bool
compileInheritedEnvKey key =
  not (isCompileEnvKey key)
    || any (`isPrefixOf` key) ["LD_", "DYLD_", "LC_"]
    || key `elem` ["LANG", "LANGUAGE", "LOCPATH", "GHC_CHARENC"]

-- | Collect package DB operations in order and recognize explicit environment selection.
packageInputs :: [String] -> ([String], Bool, Maybe String)
packageInputs = go [] True Nothing
  where
    go ops user packageEnv = \case
      [] -> (reverse ops, user, packageEnv)
      "-package-env" : value : rest -> go ops user (Just value) rest
      arg : rest
        | Just value <- joinedPackageValue "-package-env" arg -> go ops user (Just value) rest
        | arg `elem` ["-package-db", "-package-conf"]
        , _ : remaining <- rest ->
            go ("path" : ops) user packageEnv remaining
        | Just _ <- joinedPackageValue "-package-db" arg <|> joinedPackageValue "-package-conf" arg ->
            go ("path" : ops) user packageEnv rest
        | arg `elem` ["-clear-package-db", "-no-user-package-db", "-no-user-package-conf"] ->
            go (arg : ops) False packageEnv rest
        | arg == "-user-package-db" -> go (arg : ops) True packageEnv rest
        | arg `elem` ["-global-package-db", "-no-global-package-db"] ->
            go (arg : ops) user packageEnv rest
        | Set.member arg sepFlags
        , _ : remaining <- rest ->
            go ops user packageEnv remaining
        | otherwise -> go ops user packageEnv rest

-- | Watch both locations GHC can use for its versioned user database.
compileUserDbs ::
  FilePath ->
  FilePath ->
  Maybe String ->
  Bool ->
  Bool ->
  Bool ->
  IO (Maybe (Maybe FilePath, [FilePath]))
compileUserDbs self cwd selectedEnv userDb customTool override
  | override || maybe False (/= "-") selectedEnv = pure Nothing
  | selectedEnv == Just "-" && not userDb = pure (Just (Nothing, []))
  | customTool = pure Nothing
  | otherwise = do
      suffix <- readFirstLine (self ++ ".pkg-subdir")
      case suffix of
        Nothing -> pure Nothing
        Just versioned -> do
          result <- tryIOError do
            home <- getHomeDirectory
            legacy <- getAppUserDataDirectory "ghc"
            xdg <- getXdgDirectory XdgData "ghc"
            let appDirs = map (</> versioned) [legacy, xdg]
                ancestors dir
                  | takeDirectory dir == dir || dir == home = []
                  | otherwise = dir : ancestors (takeDirectory dir)
                local name = name </> (".ghc.environment." ++ versioned)
                defaultEnv dir = dir </> "environments" </> "default"
            active <-
              if selectedEnv == Just "-"
                then pure False
                else or <$> traverse doesFileExist (map local (ancestors cwd) ++ map defaultEnv appDirs)
            roots <- if userDb then filterM doesDirectoryExist appDirs else pure []
            let selectedRoot = case roots of
                  root : _ -> Just root
                  [] -> Nothing
            pure $
              if active
                then Nothing
                else Just (selectedRoot, [dir </> "package.conf.d" | userDb, dir <- appDirs])
          pure (either (const Nothing) id result)

statFingerprint :: FilePath -> IO Fingerprint
statFingerprint path = do
  eSt <- tryIOError (getFileStatus path)
  pure $ case eSt of
    Left _ -> fingerprintString "missing"
    Right st ->
      fingerprintString
        ( "present:"
            ++ show (deviceID st, fileID st, statusChangeTimeHiRes st, modificationTimeHiRes st, fileSize st)
        )

-- Compute a 32-hex-character socket key. See Note [Deterministic Worker Socket Keys].
computeSocketKey ::
  FilePath ->
  FilePath ->
  Maybe FilePath ->
  Word64 ->
  Word64 ->
  [String] ->
  Maybe FilePath ->
  Maybe String ->
  [FilePath] ->
  IO String
computeSocketKey realGhcCanon daemonCanon mbTopDir wayMask dbFlagsMask dbOps userRoot xdgDataHome pkgDbs = do
  ghcStatFp <- statFingerprint realGhcCanon
  daemonStatFp <- statFingerprint daemonCanon
  topDirFps <- case mbTopDir of
    Nothing -> pure [fingerprintString "no-topdir"]
    Just td -> do
      cacheFp <- statFingerprint (td </> "package.conf.d" </> "package.cache")
      pure [fingerprintString ("topdir:" ++ td), cacheFp]
  resolvedDbs <- mapM canonicalizeOrKeep pkgDbs
  dbFps <-
    concat
      <$> mapM
        ( \db -> do
            dbFp <- statFingerprint db
            cacheFp <- statFingerprint (db </> "package.cache")
            pure [fingerprintString ("db:" ++ db), dbFp, cacheFp]
        )
        resolvedDbs
  let parts =
        [ fingerprintString "ghc-cli-worker-v2"
        , fingerprintString realGhcCanon
        , ghcStatFp
        , fingerprintString daemonCanon
        , daemonStatFp
        , fingerprintString ("ways:" ++ show wayMask)
        , fingerprintString ("dbflags:" ++ show (dbFlagsMask, dbOps, userRoot))
        , fingerprintString ("XDG_DATA_HOME:" ++ show xdgDataHome)
        ]
          ++ topDirFps
          ++ dbFps
      Fingerprint w1 w2 = fingerprintFingerprints parts
  pure (padHex16 w1 ++ padHex16 w2)
  where
    padHex16 :: Word64 -> String
    padHex16 w =
      let s = showHex w ""
       in replicate (16 - length s) '0' ++ s

queryLibDirFromGhc :: FilePath -> IO (Maybe FilePath)
queryLibDirFromGhc realGhc = do
  eOut <- tryIOError (readProcess realGhc ["--print-libdir"] "")
  pure $ case eOut of
    Left _ -> Nothing
    Right out ->
      let trimmed = reverse (dropWhile (`elem` ['\r', '\n']) (reverse out))
       in if null trimmed then Nothing else Just trimmed

connectOrSpawnDaemon ::
  FilePath ->
  FilePath ->
  FilePath ->
  Maybe FilePath ->
  String ->
  String ->
  String ->
  [String] ->
  IO (Maybe SocketFd)
connectOrSpawnDaemon sockDir sockPath daemonBin mbTopDir idleTimeout maxRequests maxRssMb daemonRtsArgs = do
  _ <- tryIOError do
    createDirectoryIfMissing True sockDir
    setFileMode sockDir 0o700
  let lockPath = sockPath ++ ".lock"
  eRes <- try @SomeException $
    withExclusiveFlock lockPath do
      mbExisting <- connectUnixMaybe sockPath
      case mbExisting of
        Just sock -> pure (Just sock)
        Nothing -> do
          spawnDetachedDaemon (sockPath ++ ".log")
          pollUntilListening (5000 :: Int)
  pure $ case eRes of
    Right mb -> mb
    Left _ -> Nothing
  where
    daemonArgs =
      ["--socket", sockPath]
        ++ maybe [] (\td -> ["--topdir", td]) mbTopDir
        ++ ["--idle-timeout", idleTimeout, "--max-requests", maxRequests, "--max-rss-mb", maxRssMb]
        ++ daemonRtsArgs

    spawnDetachedDaemon logPath = do
      parentEnv <- getEnvironment
      let cleanEnv = filter ((/= "GHCRTS") . fst) parentEnv
      bracket (openFile "/dev/null" ReadMode) (tryIOError . hClose) \devNullH ->
        bracket (openFile logPath AppendMode) (tryIOError . hClose) \logH -> do
          _ <- tryIOError (setFileMode logPath 0o600)
          let cp =
                (proc daemonBin daemonArgs)
                  { cwd = Just "/"
                  , env = Just cleanEnv
                  , std_in = UseHandle devNullH
                  , std_out = UseHandle logH
                  , std_err = UseHandle logH
                  , close_fds = True
                  , new_session = True
                  }
          _ <- createProcess cp
          pure ()

    pollUntilListening 0 = pure Nothing
    pollUntilListening remaining = do
      mbSock <- connectUnixMaybe sockPath
      case mbSock of
        Just sock -> pure (Just sock)
        Nothing -> do
          threadDelay 2_000
          pollUntilListening (remaining - 1)
