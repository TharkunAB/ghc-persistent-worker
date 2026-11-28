{-# LANGUAGE CPP #-}
{-# LANGUAGE GADTs #-}

-- | Persistent GHC session state and single-module @-c@ compilation driver.
module CliWorker.Compiler (
  WorkerState,
  newWorkerState,
  compileSingleModule,
  checkFlags,
) where

import CliWorker.Compat (
  UnitDbCache,
  emptyUnitDbCache,
  initFreshUnits,
  mkHomeUnitEnvCompat,
  mkRequestUnitEnv,
 )
import CliWorker.DependencyScan (DependencyScanner, newDependencyScanner, scanDependencies)
#ifdef GHC_WORKER_IFACE_CACHE
import CliWorker.InterfaceCache (newInterfaceCache, reuseInterface)
import GHC.Driver.Hooks (readIfaceHook)
#endif
import CliWorker.Socket (
  CompileRequest (..),
  CompileResponse (..),
  isCompileEnvKey,
  retryWithRealGhc,
  withCaptureHandles,
 )
import Control.Concurrent.MVar (MVar, modifyMVar, newMVar, readMVar)
import Control.Concurrent.STM (
  TVar,
  atomically,
  modifyTVar',
  newTVarIO,
  readTVar,
  retry,
  writeTVar,
 )
import Control.Exception (
  Exception (..),
  SomeAsyncException (..),
  SomeException,
  bracket_,
  finally,
  throwIO,
  try,
 )
import Control.Monad (forM_, unless, when)
import Data.IORef (newIORef, readIORef)
import Data.Int (Int32)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import GHC (
  DynFlags (..),
  GeneralFlag (..),
  GhcException (..),
  GhcLink (..),
  GhcMode (..),
  gopt,
  noSrcSpan,
  parseDynamicFlags,
  parseTargetFiles,
  setTopSessionDynFlags,
 )
import GHC.Data.FastString (getFastStringTable, getFastStringZEncCounter)
import GHC.Driver.Config.Diagnostic (initDiagOpts, initPrintConfig)
import GHC.Driver.Config.Logger (initLogFlags)
import GHC.Driver.DynFlags (PackageDBFlag (..), PkgDbRef (..), TrustFlag (..))
import GHC.Driver.Env (HscEnv (..), hscSetFlags)
import GHC.Driver.Env.KnotVars (emptyKnotVars)
import GHC.Driver.Errors (printMessages, printOrThrowDiagnostics)
import GHC.Driver.Errors.Types (GhcMessage (..))
import GHC.Driver.Flags (DumpFlag (Opt_D_dump_faststrings, Opt_D_faststring_stats))
import GHC.Driver.Main (initHscEnv)
import GHC.Driver.Monad (Session (Session), unGhc)
import GHC.Driver.Phases (StopPhase (NoStop))
import GHC.Driver.Pipeline (oneShot)
import GHC.Driver.Session (isNoLink, updatePlatformConstants, ways)
#if MIN_VERSION_ghc(10,1,0) && !MIN_VERSION_ghc(10,2,0)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BS8
import Data.ByteString.Internal (fromForeignPtr)
import Data.Char (isSpace, toLower)
import GHC.Data.EnumSet qualified as EnumSet
import GHC.Data.StringBuffer (StringBuffer (..), lexemeToString)
import GHC.Driver.Hooks (runPhaseHook)
import GHC.Driver.Pipeline.Execute (runPhase)
import GHC.Driver.Pipeline.Phases (PhaseHook (..), TPhase (..))
import GHC.Driver.Session (pgm_P, xopt)
import GHC.LanguageExtensions qualified as LangExt
import GHC.Unit.Module.ModSummary (ModSummary (ms_hspp_buf))
import GHC.Unit.Module.Status (HscRecompStatus (..))
#endif
import GHC.Platform.Constants (PlatformConstants)
import GHC.Runtime.Interpreter.Types (Interp)
import GHC.Settings.Config (cBooterVersion, cProjectVersion, cStage)
import GHC.Types.Error (MessageClass (MCOutput))
import GHC.Types.SourceError (SourceError, srcErrorMessages)
import GHC.Types.SrcLoc (mkGeneralLocated, unLoc)
import GHC.Unit.Env (UnitEnv (ue_eps))
import GHC.Unit.External (initExternalUnitCache)
import GHC.Unit.Finder (initFinderCache)
import GHC.Unit.Home (HomeUnit)
import GHC.Unit.Home.Graph qualified as HUG
import GHC.Unit.Home.PackageTable (emptyHomePackageTable)
import GHC.Unit.State (UnitState)
import GHC.Unit.Types (UnitId)
import GHC.Utils.Logger (
  DumpFormat (FormatText),
  Logger,
  defaultLogActionWithHandles,
  initLogger,
  logFlags,
  logHasDumpFlag,
  pushLogHook,
  putDumpFileMaybe,
  putLogMsg,
  setLogFlags,
 )
import GHC.Utils.Outputable (
  Outputable (ppr),
  char,
  ftext,
  hang,
  hcat,
  int,
  nest,
  showSDocUnsafe,
  text,
  vcat,
  ($$),
  (<+>),
 )
import GHC.Utils.TmpFs (TmpFs, cleanTempDirs, cleanTempFiles, initTmpFs)
import System.Directory (setCurrentDirectory)
import System.Environment (getEnvironment, lookupEnv, setEnv, unsetEnv)
import System.Exit (ExitCode (..))
import System.FilePath (takeExtension)
import System.IO (Handle, hFlush, hPutStr, hPutStrLn)
import System.Posix.Env qualified as PosixEnv

{- Note [One-shot interface state]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
The driver uses OneShot for -c. The one-shot pipeline loads home and package
interfaces into the ExternalPackageState (EPS). An EPS entry can contain an
interface or a lazy typechecking action that holds the request's logger.

Create an EPS for each request. A later request can use a different home
interface for the same module name, and its diagnostics need its own logger.
Keep the NameCache and unit database cache across requests.
-}

{- Note [Cohort Gate for Process Context]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
POSIX 'chdir' and 'setenv' mutate process-global state. In glibc, 'setenv' is not
thread-safe if another OS thread calls 'getenv' concurrently.

'CohortGate' coordinates concurrent requests safely:
- Requests that share the same '(cwd, env)' cohort (and do not require exclusive
  interpreter/plugin state) run concurrently across GHC RTS capabilities without
  calling 'chdir' or 'setenv'. This covers parallel package builds such as Hadrian
  and Cabal under '-jN'.
- When a request arrives with a different '(cwd, env)' or requires exclusive execution,
  it waits in FIFO order until active requests finish ('cgActive == 0'), applies the
  new 'cwd' and environment variables while no other compilation thread is active,
  and then starts a new cohort.
- Template Haskell can read any compile environment variable. The socket
  identifies inherited keys that the shim does not send. Update forwarded
  keys at each context switch and remove any absent keys, including keys
  inherited when the daemon started. Scan requests retain the previous
  context handling.
-}

{- Note [Monotonic Uniques and Persistent NameCache]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
GHC's 'NameCache' allocates 'Unique' values for external 'Name's from the same C RTS
'genSym' counter used by 'mkSplitUniqSupply'. Calling 'initUniqSupply' after the daemon
has populated 'NameCache' and 'EPS' rewinds 'genSym' and causes newly loaded external
identifiers to collide with existing 'TyCon' or 'Id' uniques in 'eps_PTE'.

Therefore, the daemon never rewinds 'initUniqSupply' after startup, and 'ghc-shim'
forwards explicit '-dinitial-unique' / '-dunique-increment' invocations directly to
cold 'real_ghc'. Module ABI hashes ('mi_mod_hash') remain identical across cold and
persistent compilations because GHC hashes logical '(UnitId, ModuleName, OccName)'
fingerprints rather than transient internal 'Unique' numbers.
-}

-- | Cached unit environment for a given set of package flags.
data CachedUnit = CachedUnit
  { cuUnitState :: !UnitState
  , cuHomeUnit :: !HomeUnit
  , cuConstants :: !(Maybe PlatformConstants)
  }

-- | Key identifying a home unit's package database and visibility configuration.
data UnitCacheKey = UnitCacheKey
  { uckHomeUnit :: !UnitId
  , uckPkgName :: !(Maybe String)
  , uckEnvScope :: !(Maybe FilePath)
  , uckRenderedFlags :: !String
  }
  deriving stock (Eq, Ord)

-- | Cohort key for process-global working directory and environment variables.
data ProcessContext = ProcessContext
  { pcCwd :: !FilePath
  , pcEnv :: ![(String, String)]
  }
  deriving stock (Eq)

data CohortGate = CohortGate
  { cgActive :: !(TVar Int)
  , cgWaiting :: !(TVar Int)
  , cgCurrentCtx :: !(TVar (Maybe ProcessContext))
  , cgExclusive :: !(TVar Bool)
  , cgSwitchLock :: !(MVar ())
  }

-- | Persistent compiler worker state shared across requests on one socket.
data WorkerState = WorkerState
  { wsBaseEnv :: !HscEnv
  , wsUnitLock :: !(MVar UnitDbCache)
  , wsUnitCache :: !(TVar (Map UnitCacheKey CachedUnit))
  , wsInterp :: !(TVar (Maybe Interp))
  , wsInitialEnv :: !(Map String (Maybe String))
  , wsScanner :: !DependencyScanner
  , wsGuardedEnv :: !GuardedEnv
  , wsGate :: !CohortGate
  }

trackedEnvKeys :: [String]
trackedEnvKeys =
  [ "PATH"
  , "TMPDIR"
  , "TEMP"
  , "TMP"
  , "HOME"
  , "LANG"
  , "LC_ALL"
  , "LC_CTYPE"
  , "TERM"
  , "GHC_ENVIRONMENT"
  , "C_INCLUDE_PATH"
  , "CPLUS_INCLUDE_PATH"
  , "LIBRARY_PATH"
  , "LD_LIBRARY_PATH"
  , "CPATH"
  , "NO_COLOR"
  ]

-- | Initialize a fresh persistent 'WorkerState' using @mbTopDir@ as GHC's @libdir@.
newWorkerState :: Maybe FilePath -> IO WorkerState
newWorkerState mbTopDir = do
  wsBaseEnv <- initHscEnv mbTopDir
  wsScanner <- newDependencyScanner mbTopDir
  wsGuardedEnv <- newGuardedEnv wsBaseEnv
  wsUnitLock <- newMVar emptyUnitDbCache
  wsUnitCache <- newTVarIO Map.empty
  wsInterp <- newTVarIO (hsc_interp wsBaseEnv)
  initialPairs <- mapM (\k -> (k,) <$> lookupEnv k) trackedEnvKeys
  let wsInitialEnv = Map.fromList initialPairs
  cgActive <- newTVarIO 0
  cgWaiting <- newTVarIO 0
  cgCurrentCtx <- newTVarIO Nothing
  cgExclusive <- newTVarIO False
  cgSwitchLock <- newMVar ()
  let wsGate = CohortGate {cgActive, cgWaiting, cgCurrentCtx, cgExclusive, cgSwitchLock}
  pure
    WorkerState
      { wsBaseEnv
      , wsUnitLock
      , wsUnitCache
      , wsInterp
      , wsInitialEnv
      , wsScanner
      , wsGuardedEnv
      , wsGate
      }

applyProcessContext :: Map String (Maybe String) -> Bool -> ProcessContext -> IO ()
applyProcessContext initialDefaults isScan ProcessContext {pcCwd, pcEnv} = do
  setCurrentDirectory pcCwd
  let reqMap = Map.fromList pcEnv
  if isScan
    then do
      forM_ (Map.toList initialDefaults) \(k, mbDefault) ->
        case Map.lookup k reqMap of
          Just val -> setEnv k val
          Nothing -> maybe (unsetEnv k) (setEnv k) mbDefault
      forM_ pcEnv \(k, v) ->
        unless (Map.member k initialDefaults) do
          setEnv k v
    else do
      current <- Map.fromList <$> getEnvironment
      forM_ (filter isCompileEnvKey (Map.keys (Map.difference current reqMap))) unsetEnv
      forM_ (Map.toList (Map.differenceWith changed reqMap current)) \(k, v) ->
        PosixEnv.setEnv k v True
  where
    changed new old
      | old == new = Nothing
      | otherwise = Just new

withCohortGate :: WorkerState -> ProcessContext -> Bool -> Bool -> IO a -> IO a
withCohortGate ws ctx isScan wantExclusive action =
  bracket_ acquire release action
  where
    CohortGate {cgActive, cgWaiting, cgCurrentCtx, cgExclusive, cgSwitchLock} = ws.wsGate

    acquire = do
      fastJoin <- atomically do
        active <- readTVar cgActive
        waiting <- readTVar cgWaiting
        excl <- readTVar cgExclusive
        mbCur <- readTVar cgCurrentCtx
        if not wantExclusive
          && not excl
          && waiting == 0
          && active > 0
          && mbCur == Just ctx
          then do
            writeTVar cgActive (active + 1)
            pure True
          else pure False
      unless fastJoin do
        modifyMVar cgSwitchLock \_ -> do
          needSwitch <- atomically do
            active <- readTVar cgActive
            excl <- readTVar cgExclusive
            mbCur <- readTVar cgCurrentCtx
            if not wantExclusive && not excl && active > 0 && mbCur == Just ctx
              then do
                writeTVar cgActive (active + 1)
                pure False
              else pure True
          when needSwitch do
            bracket_
              (atomically (modifyTVar' cgWaiting (+ 1)))
              (atomically (modifyTVar' cgWaiting (\n -> n - 1)))
              do
                atomically do
                  active <- readTVar cgActive
                  when (active > 0) retry
                applyProcessContext ws.wsInitialEnv isScan ctx
                atomically do
                  writeTVar cgCurrentCtx (Just ctx)
                  writeTVar cgExclusive wantExclusive
                  writeTVar cgActive 1
          pure ((), ())

    release =
      atomically do
        active <- readTVar cgActive
        let active' = active - 1
        writeTVar cgActive active'
        when (active' == 0) do
          writeTVar cgExclusive False

mkUnitCacheKey :: FilePath -> [(String, String)] -> DynFlags -> UnitCacheKey
mkUnitCacheKey cwd envPairs dflags =
  UnitCacheKey
    { uckHomeUnit = homeUnitId_ dflags
    , uckPkgName = thisPackageName dflags
    , uckEnvScope = envScope
    , uckRenderedFlags = rendered
    }
  where
    ghcEnvVar = lookup "GHC_ENVIRONMENT" envPairs
    noPkgEnv = packageEnv dflags == Just "-" || ghcEnvVar == Just "-"
    hasPathDb = any isExplicitPkgDbPath (packageDBFlags dflags)
    -- Include cwd when GHC may search for a local .ghc.environment file or custom DB path.
    envScope
      | noPkgEnv && not hasPathDb = Nothing
      | otherwise = Just (cwd ++ "|" ++ show ghcEnvVar)

    isExplicitPkgDbPath = \case
      PackageDB (PkgDbPath _) -> True
      _ -> False

    rendered =
      showSDocUnsafe $
        vcat
          [ text (show (packageEnv dflags))
          , text (show (map renderPkgDb (packageDBFlags dflags)))
          , ppr (packageFlags dflags)
          , ppr (pluginPackageFlags dflags)
          , text (show (map renderTrust (trustFlags dflags)))
          , text (show (ways dflags))
          , ppr (gopt Opt_HideAllPackages dflags)
          , ppr (gopt Opt_HideAllPluginPackages dflags)
          , ppr (gopt Opt_DistrustAllPackages dflags)
          , ppr (gopt Opt_AutoLinkPackages dflags)
          , ppr (homeUnitInstanceOf_ dflags)
          , ppr (homeUnitInstantiations_ dflags)
          ]

    renderPkgDb = \case
      PackageDB GlobalPkgDb -> "global"
      PackageDB UserPkgDb -> "user"
      PackageDB (PkgDbPath p) -> "path:" ++ show p
      NoUserPackageDB -> "no-user"
      NoGlobalPackageDB -> "no-global"
      ClearPackageDBs -> "clear"

    renderTrust = \case
      TrustPackage s -> "trust:" ++ s
      DistrustPackage s -> "distrust:" ++ s

ensureCachedUnit ::
  WorkerState ->
  Logger ->
  FilePath ->
  [(String, String)] ->
  DynFlags ->
  IO (UnitState, HomeUnit, DynFlags)
ensureCachedUnit ws logger cwd envPairs dflags0 = do
  let key = mkUnitCacheKey cwd envPairs dflags0
  cached <- atomically (Map.lookup key <$> readTVar ws.wsUnitCache)
  case cached of
    Just CachedUnit {cuUnitState, cuHomeUnit, cuConstants} -> do
      dflags1 <- updatePlatformConstants dflags0 cuConstants
      pure (cuUnitState, cuHomeUnit, dflags1)
    Nothing ->
      modifyMVar ws.wsUnitLock \dbCache0 -> do
        recheck <- atomically (Map.lookup key <$> readTVar ws.wsUnitCache)
        case recheck of
          Just CachedUnit {cuUnitState, cuHomeUnit, cuConstants} -> do
            dflags1 <- updatePlatformConstants dflags0 cuConstants
            pure (dbCache0, (cuUnitState, cuHomeUnit, dflags1))
          Nothing -> do
            (dbCache1, us, hu, mconstants) <- initFreshUnits logger ws.wsBaseEnv dbCache0 dflags0
            dflags1 <- updatePlatformConstants dflags0 mconstants
            let entry = CachedUnit {cuUnitState = us, cuHomeUnit = hu, cuConstants = mconstants}
            -- Only cache across requests when GHC will not emit a package-env info line.
            let noPkgEnv =
                  packageEnv dflags1 == Just "-"
                    || lookup "GHC_ENVIRONMENT" envPairs == Just "-"
            when noPkgEnv do
              atomically (modifyTVar' ws.wsUnitCache (Map.insert key entry))
            pure (dbCache1, (us, hu, dflags1))

showVerboseBanner :: Handle -> DynFlags -> IO ()
showVerboseBanner errH dflags =
  when (verbosity dflags >= 2) do
    hPutStr errH "Glasgow Haskell Compiler, Version "
    hPutStr errH cProjectVersion
    hPutStr errH ", stage "
    hPutStr errH cStage
    hPutStr errH " booted by GHC version "
    hPutStrLn errH cBooterVersion

dumpFinalFastStringStats :: Logger -> IO ()
dumpFinalFastStringStats logger = do
  when (logHasDumpFlag logger Opt_D_faststring_stats) do
    segments <- getFastStringTable
    hasZ <- getFastStringZEncCounter
    let buckets = concat segments
        bucketsPerSegment = map length segments
        entriesPerBucket = map length buckets
        entries = sum entriesPerBucket
        pcntOf x y = hcat [int ((x * 100) `quot` max 1 y), char '%']
        msg =
          text "FastString stats:"
            $$ nest
              4
              ( vcat
                  [ text "segments:         " <+> int (length segments)
                  , text "buckets:          " <+> int (sum bucketsPerSegment)
                  , text "entries:          " <+> int entries
                  , text "largest segment:  " <+> int (maximum bucketsPerSegment)
                  , text "smallest segment: " <+> int (minimum bucketsPerSegment)
                  , text "longest bucket:   " <+> int (maximum entriesPerBucket)
                  , text "has z-encoding:   " <+> (hasZ `pcntOf` entries)
                  ]
              )
    putLogMsg logger (logFlags logger) MCOutput noSrcSpan msg
  when (logHasDumpFlag logger Opt_D_dump_faststrings) do
    fss <- getFastStringTable
    let pprTable = zipWith pprSegment fss [0 ..]
        pprSegment s n = hang (text "Segment" <+> int n) 2 (vcat (zipWith pprBucket s [0 ..]))
        pprBucket b n = hang (text "Bucket" <+> int n) 2 (vcat (map ftext b))
    putDumpFileMaybe logger Opt_D_dump_faststrings "FastStrings" FormatText (vcat pprTable)

needsExclusiveGate :: [String] -> Bool
needsExclusiveGate =
  any \a ->
    a == "-XTemplateHaskell"
      || a == "-XQuasiQuotes"
      || take 9 a == "-fplugin="
      || a == "-fplugin"
      || a == "-plugin-package"

{- Note [Per-Request Logger Without makeThreadSafe]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Do NOT wrap the per-request 'Logger' with 'GHC.Utils.Logger.makeThreadSafe'.
In GHC, 'makeThreadSafe' creates a single non-reentrant 'MVar' and wraps both
'log_hook' and 'dump_hook' with 'withMVar lock'. When a dump flag such as
'-ddump-ds' or '-ddump-stg-final' runs without '-ddump-to-file', 'putDumpFile'
enters 'dump_hook' (acquiring 'lock') and delegates to 'defaultDumpAction',
which calls 'fallback = putLogMsg logger', entering 'log_hook' and trying to
acquire the same 'lock' on the same thread — deadlocking immediately.

Each 'compileSingleModule' call already allocates an isolated 'Logger' and
isolated pipe 'Handle's ('outH' and 'errH', each protected by GHC's own 'Handle'
lock), so 'makeThreadSafe' is both unnecessary and unsound for console dumps.
-}

-- | Execute one @ghc -c@ request against the persistent 'WorkerState'.
compileSingleModule :: WorkerState -> CompileRequest -> IO CompileResponse
compileSingleModule ws CompileRequest {reqCwd, reqArgs, reqEnv} = do
  let ctx = ProcessContext {pcCwd = reqCwd, pcEnv = reqEnv}
      isScan = take 1 reqArgs == ["-M"]
      wantExcl = isScan || needsExclusiveGate reqArgs
  withCohortGate ws ctx isScan wantExcl do
    (exitCode, respStdout, respStderr) <- withCaptureHandles \outH errH -> do
      rawLogger <- initLogger
      -- See Note [Per-Request Logger Without makeThreadSafe].
      let logger0 = pushLogHook (const (defaultLogActionWithHandles outH errH)) rawLogger
      if isScan
        then do
          result <- try @SomeException (scanDependencies ws.wsScanner logger0 reqArgs)
          case result of
            Left ex | Just (SomeAsyncException _) <- fromException ex -> throwIO ex
            Left ex -> do
              when (lookup "GHC_WORKER_TRACE_DEPS" reqEnv == Just "1") $
                hPutStrLn errH ("ghc-worker-deps: " ++ displayException ex)
              pure retryWithRealGhc
            Right Nothing -> pure retryWithRealGhc
            Right (Just stats) -> do
              when (lookup "GHC_WORKER_TRACE_DEPS" reqEnv == Just "1") $
                hPutStrLn errH ("ghc-worker-deps: " ++ stats)
              pure 0
        else do
          tmpfs <- initTmpFs
          runCompile ws reqCwd reqEnv reqArgs outH errH logger0 tmpfs
    pure CompileResponse {respExitCode = exitCode, respStdout, respStderr}

{- Note [Check-only compilation]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
The worker runs GHC's recompilation check with fresh request state.
An up-to-date module still needs GHC's normal one-shot postprocessing.
For example, GHC can touch the object to satisfy a build system.
If a later phase is needed, the shim runs the original command with stock
GHC. Stop before a preprocessor, plugin, or splice can run twice. Discard
diagnostics from the abandoned check. The stock command emits them again.
-}

-- | Ask the shim to repeat this request with the configured compiler.
data CheckRetry = CheckRetry deriving stock (Show)

instance Exception CheckRetry

-- | Check that a recompilation probe can read inputs without running tools.
checkFlags :: DynFlags -> Bool
#if MIN_VERSION_ghc(10,1,0) && !MIN_VERSION_ghc(10,2,0)
checkFlags flags = safeCompileFlags flags && not (xopt LangExt.Cpp flags)

safeCompileFlags :: DynFlags -> Bool
safeCompileFlags flags =
  verbosity flags <= 1
    && null (EnumSet.toList (dumpFlags flags))
    && null (pluginModNames flags)
    && null (externalPluginSpecs flags)
    && not (gopt Opt_Pp flags)
    && not (xopt LangExt.TemplateHaskell flags)
    && not (xopt LangExt.TemplateHaskellQuotes flags)
    && not (gopt Opt_ExternalInterpreter flags)
    && not (gopt Opt_KeepTmpFiles flags)
    && gopt Opt_KeepHiFiles flags
    && gopt Opt_KeepOFiles flags
#else
checkFlags _ = False
#endif

-- | Admit deterministic one-shot requests with stock CPP and no interpreter.
residentFlags :: DynFlags -> DynFlags -> Bool
#if MIN_VERSION_ghc(10,1,0) && !MIN_VERSION_ghc(10,2,0)
residentFlags baseline flags =
  safeCompileFlags flags
    && gopt Opt_ObjectDeterminism flags
    && not (xopt LangExt.QuasiQuotes flags)
    && pgm_P flags == pgm_P baseline
#else
residentFlags _ _ = False
#endif

{- Note [Resident code generation]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
The opt-in mode uses the stock one-shot pipeline on GHC 10.1. Keep
the finder, typechecked interface state and temporary files local to
each request. Share only the existing cache of stock-decoded interfaces.

Check effective flags after source pragmas and again after stock CPP.
An ANN pragma can run code without TemplateHaskell enabled, so check
the actual Haskell input before the typechecker sees it. A failed
admission can delegate before typechecking or writing build outputs.
Once compilation starts, return its own diagnostics and exit status.
-}

-- | Guard the stock phases that can run tools or reach the typechecker.
guardedCompileEnv :: Bool -> DynFlags -> HscEnv -> HscEnv
#if MIN_VERSION_ghc(10,1,0) && !MIN_VERSION_ghc(10,2,0)
guardedCompileEnv checkOnly baseline env =
  env {hsc_hooks = (hsc_hooks env) {runPhaseHook = Just (PhaseHook guardedPhase)}}
  where
    require flags =
      unless (if checkOnly then checkFlags flags else residentFlags baseline flags) $
        throwIO CheckRetry

    guardedPhase :: TPhase a -> IO a
    guardedPhase phase = case phase of
      T_FileArgs {} -> do
        result@(flags, _, _) <- runPhase phase
        require flags
        pure result
      T_Cpp _ active _ | not checkOnly -> do
        require (hsc_dflags active)
        runPhase phase
      T_HscRecomp _ active _ _ -> do
        require (hsc_dflags active)
        result@(_, _, status) <- runPhase phase
        case status of
          HscRecompNeeded {} | checkOnly -> throwIO CheckRetry
          _ -> pure result
      T_Hsc _ summary | not checkOnly -> do
        unless (maybe False (not . hasAnnotationPragma) (ms_hspp_buf summary)) $
          throwIO CheckRetry
        runPhase phase
      T_Unlit {} -> throwIO CheckRetry
      T_HsPp {} -> throwIO CheckRetry
      _ | checkOnly -> throwIO CheckRetry
        | otherwise -> runPhase phase

-- | Recognize possible ANN pragmas in the input GHC will compile.
hasAnnotationPragma :: StringBuffer -> Bool
hasAnnotationPragma buffer@StringBuffer {buf, cur, len} =
  go (fromForeignPtr buf cur (len - cur))
  where
    go bytes =
      case BS.breakSubstring (BS8.pack "{-#") bytes of
        (_, rest)
          | BS.null rest -> False
          | otherwise ->
              let body = BS.drop 3 rest
                  pragma = lexemeToString buffer {cur = len - BS.length body} (BS.length body)
               in map toLower (take 3 (dropWhile isSpace pragma)) == "ann" || go body
#else
guardedCompileEnv _ _ = id
#endif

-- | Configure a guarded request in its working directory and environment.
type GuardedEnv = Bool -> FilePath -> [(String, String)] -> HscEnv -> HscEnv

-- | Share the stock-decoded interface cache across guarded requests.
newGuardedEnv :: HscEnv -> IO GuardedEnv
#ifdef GHC_WORKER_IFACE_CACHE
newGuardedEnv baseEnv = do
  cache <- newInterfaceCache (hsc_NC baseEnv)
  pure $ \checkOnly cwd envPairs env ->
    let guarded = guardedCompileEnv checkOnly (hsc_dflags baseEnv) env
     in if lookup "GHC_WORKER_CHECK_IFACE_CACHE" envPairs == Just "1"
          then guarded
            { hsc_hooks = (hsc_hooks guarded) {readIfaceHook = Just (reuseInterface cache cwd)}
            }
          else guarded
#else
newGuardedEnv baseEnv = pure $ \checkOnly _ _ -> guardedCompileEnv checkOnly (hsc_dflags baseEnv)
#endif

runCompile ::
  WorkerState ->
  FilePath ->
  [(String, String)] ->
  [String] ->
  Handle ->
  Handle ->
  Logger ->
  TmpFs ->
  IO Int32
runCompile ws cwd envPairs argv outH errH logger0 tmpfs = do
  let checkOnly = lookup "GHC_WORKER_CHECK_ONLY" envPairs == Just "1"
      resident = not checkOnly && lookup "GHC_WORKER_RESIDENT_COMPILE" envPairs == Just "1"
      baseEnv = ws.wsBaseEnv
      dflags0 =
        (hsc_dflags baseEnv)
          { ghcMode = OneShot
          , ghcLink = NoLink
          , verbosity = 1
          }
      logger1 = setLogFlags logger0 (initLogFlags dflags0)
      -- Translate the driver mode flag '-c' into '-no-link', matching GHC's parseModeFlags.
      dynArgv = [if a == "-c" then "-no-link" else a | a <- argv]
      locatedArgs = map (mkGeneralLocated "on the commandline") dynArgv

  let cleanup dflags logger =
        unless (gopt Opt_KeepTmpFiles dflags) do
          cleanTempFiles logger tmpfs
          cleanTempDirs logger tmpfs

  res <- try @SomeException do
    (dflags1, fileishArgs, dynFlagWarns) <-
      parseDynamicFlags logger1 dflags0 locatedArgs
    let logger2 = setLogFlags logger1 (initLogFlags dflags1)
        diagOpts = initDiagOpts dflags1
        printCfg = initPrintConfig dflags1

    ( do
        printOrThrowDiagnostics logger2 printCfg diagOpts (GhcDriverMessage <$> dynFlagWarns)
        showVerboseBanner errH dflags1

        let (dflags2, srcs, objs) = parseTargetFiles dflags1 (map unLoc fileishArgs)
        unless (null objs) do
          throwIO (UsageError ("unrecognised object input in -c worker: " ++ unwords objs))
        unless (length srcs == 1) do
          throwIO (UsageError "expected one input file in -c worker")

        when (checkOnly || resident) do
          let ordinarySource = case srcs of
                [(path, Nothing)] -> takeExtension path == ".hs"
                _ -> False
              supported = if checkOnly
                then checkFlags dflags2
                else residentFlags (hsc_dflags baseEnv) dflags2
          unless (ordinarySource && supported && isNoLink (ghcLink dflags2)) $
            throwIO CheckRetry

        (unitState, homeUnit, dflags4) <- ensureCachedUnit ws logger2 cwd envPairs dflags2

        reqHpt <- emptyHomePackageTable
        reqFc <- initFinderCache
        reqEps <- initExternalUnitCache
        mbCachedInterp <- atomically (readTVar ws.wsInterp)
        dbCacheSnap <- readMVar ws.wsUnitLock

        let uid = homeUnitId_ dflags4
            hue = mkHomeUnitEnvCompat dbCacheSnap unitState dflags4 reqHpt homeUnit
            hug = HUG.unitEnv_singleton uid hue
            unitEnv = (mkRequestUnitEnv baseEnv uid hug dflags4) {ue_eps = reqEps}
            seedEnv =
              hscSetFlags dflags4 $
                baseEnv
                  { hsc_targets = []
                  , hsc_FC = reqFc
                  , hsc_type_env_vars = emptyKnotVars
                  , hsc_interp = mbCachedInterp
                  , hsc_unit_env = unitEnv
                  , hsc_logger = logger2
                  , hsc_tmpfs = tmpfs
                  }

        reqHscEnv0 <- case mbCachedInterp of
          _
            | checkOnly || resident ->
                pure (ws.wsGuardedEnv checkOnly cwd envPairs (seedEnv {hsc_interp = Nothing}))
          Just _ -> pure seedEnv
          Nothing -> do
            sessRef <- newIORef seedEnv
            unGhc (setTopSessionDynFlags dflags4) (Session sessRef)
            envWithInterp <- readIORef sessRef
            when (isJust (hsc_interp envWithInterp)) do
              atomically $ modifyTVar' ws.wsInterp (<|> hsc_interp envWithInterp)
            pure envWithInterp

        oneShot reqHscEnv0 NoStop srcs
        dumpFinalFastStringStats (hsc_logger reqHscEnv0)
        pure 0
      )
      `finally` cleanup dflags1 logger2

  hFlush outH
  hFlush errH

  case res of
    Right code -> pure code
    Left ex
      | Just (SomeAsyncException _) <- fromException ex ->
          throwIO ex
      -- The shim discards the probe's captured diagnostics before the stock
      -- driver retries. On success it returns the diagnostics unchanged.
      | checkOnly -> pure retryWithRealGhc
      | resident, Just CheckRetry <- fromException ex -> pure retryWithRealGhc
      | Just ExitSuccess <- fromException ex ->
          pure 0
      | Just (ExitFailure code) <- fromException ex ->
          pure (fromIntegral code)
      | Just (se :: SourceError) <- fromException ex -> do
          -- Re-parse flags best-effort so diagnostic formatting matches user flags.
          (dflagsErr, _, _) <-
            parseDynamicFlags logger1 dflags0 locatedArgs
              `catchAny` const (pure (dflags0, [], mempty))
          let loggerErr = setLogFlags logger1 (initLogFlags dflagsErr)
          printMessages
            loggerErr
            (initPrintConfig dflagsErr)
            (initDiagOpts dflagsErr)
            (srcErrorMessages se)
          pure 1
      | Just (ge :: GhcException) <- fromException ex -> do
          hPutStrLn errH ("ghc: " ++ showGhcEx ge)
          pure 1
      | otherwise -> do
          hPutStrLn errH ("ghc-worker-daemon: " ++ displayException ex)
          pure 1
  where
    (<|>) Nothing y = y
    (<|>) x _ = x

    catchAny :: IO a -> (SomeException -> IO a) -> IO a
    catchAny ma handler =
      try ma >>= \case
        Right a -> pure a
        Left e
          | Just (SomeAsyncException _) <- fromException e -> throwIO e
          | otherwise -> handler e

    showGhcEx :: GhcException -> String
    showGhcEx = \case
      Signal n -> "signal: " ++ show n
      UsageError s -> s
      CmdLineError s -> s
      Panic s -> "panic! (the 'impossible' happened)\n  " ++ s
      PprPanic s doc -> "panic! (the 'impossible' happened)\n  " ++ s ++ ": " ++ showSDocUnsafe doc
      Sorry s -> "sorry! (unimplemented feature or known bug)\n  " ++ s
      PprSorry s doc ->
        "sorry! (unimplemented feature or known bug)\n  "
          ++ s
          ++ ": "
          ++ showSDocUnsafe doc
      InstallationError s -> s
      ProgramError s -> s
      PprProgramError s doc -> s ++ ": " ++ showSDocUnsafe doc
