{-# LANGUAGE CPP #-}

-- | Persistent GHC session state and single-module @-c@ compilation driver.
module CliWorker.Compiler (
  WorkerState,
  newWorkerState,
  compileSingleModule,
) where

import CliWorker.Compat (
  UnitDbCache,
  emptyUnitDbCache,
  findImportedHomeModule,
  initFreshUnits,
  loadByteCodeCompat,
  mkHomeUnitEnvCompat,
  mkRequestUnitEnv,
  summariseSource,
  summaryDirectImports,
 )
import CliWorker.DependencyScan (DependencyScanner, newDependencyScanner, scanDependencies)
import CliWorker.Socket (
  CompileRequest (..),
  CompileResponse (..),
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
import Data.Foldable (for_)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Int (Int32)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Time (UTCTime)
import GHC (
  DynFlags (..),
  GeneralFlag (..),
  GhcException (..),
  GhcLink (..),
  GhcMode (..),
  IsBootInterface (..),
  ModIface,
  ModIface_ (..),
  ModSummary (..),
  ModuleName,
  gopt,
  ml_hi_file,
  moduleName,
  noSrcSpan,
  parseDynamicFlags,
  parseTargetFiles,
  setTopSessionDynFlags,
 )
import GHC.Data.FastString (getFastStringTable, getFastStringZEncCounter)
import GHC.Driver.Config.Diagnostic (initDiagOpts, initPrintConfig)
import GHC.Driver.Config.Logger (initLogFlags)
import GHC.Driver.DynFlags (PackageDBFlag (..), PkgDbRef (..), TrustFlag (..))
import GHC.Driver.Env (HscEnv (..), hscSetFlags, hsc_HPT)
import GHC.Driver.Env.KnotVars (emptyKnotVars, knotVarsFromModuleEnv)
import GHC.Driver.Errors (printMessages, printOrThrowDiagnostics)
import GHC.Driver.Errors.Types (GhcMessage (..))
import GHC.Driver.Flags (DumpFlag (Opt_D_dump_faststrings, Opt_D_faststring_stats))
import GHC.Driver.Main (initHscEnv, initModDetails)
import GHC.Driver.Messager (oneShotMsg)
import GHC.Driver.Monad (Session (Session), unGhc)
import GHC.Driver.Pipeline (compileOne')
import GHC.Driver.Session (targetProfile, updatePlatformConstants, ways, xopt)
import GHC.Iface.Binary (CheckHiWay (IgnoreHiWay), TraceBinIFace (QuietBinIFace), readBinIface)
import GHC.LanguageExtensions.Type qualified as LangExt
import GHC.Platform.Constants (PlatformConstants)
import GHC.Runtime.Interpreter.Types (Interp)
import GHC.Settings.Config (cBooterVersion, cProjectVersion, cStage)
import GHC.Types.Error (MessageClass (MCOutput))
import GHC.Types.Name.Env (emptyNameEnv)
import GHC.Types.PkgQual (PkgQual (NoPkgQual))
import GHC.Types.SourceError (SourceError, srcErrorMessages)
import GHC.Types.SrcLoc (mkGeneralLocated, unLoc)
import GHC.Unit (moduleUnitId)
import GHC.Unit.Finder (FindResult (..), initFinderCache)
import GHC.Unit.Home (HomeUnit)
import GHC.Unit.Home.Graph qualified as HUG
import GHC.Unit.Home.ModInfo (HomeModInfo (..), HomeModLinkable (..))
import GHC.Unit.Home.PackageTable (
  HomePackageTable,
  addHomeModInfoToHpt,
  emptyHomePackageTable,
  lookupHpt,
 )
import GHC.Unit.Module.Deps (Dependencies (..))
import GHC.Unit.Module.Env (mkModuleEnv)
import GHC.Unit.Module.ModIface (mi_boot)
import GHC.Unit.Module.ModSummary (isBootSummary)
import GHC.Unit.State (UnitState)
import GHC.Unit.Types (GenWithIsBoot (..), UnitId)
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
import System.Directory (
  canonicalizePath,
  doesFileExist,
  getFileSize,
  getModificationTime,
  setCurrentDirectory,
 )
import System.Environment (lookupEnv, setEnv, unsetEnv)
import System.Exit (ExitCode (..))
import System.IO (Handle, hFlush, hPutStr, hPutStrLn)

{- Note [External EPS vs Per-Request HPT]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
GHC divides loaded module interfaces into two tables:

1. ExternalPackageState (EPS), stored in 'ue_eps' inside 'HscEnv'.
   EPS caches interfaces from external package databases (-package-db).
   In OneShot mode (-c), GHC also loads home-unit (-i) interfaces into EPS.
   Once a home-unit interface enters EPS, GHC cannot evict or replace it.
   That breaks testsuite runs where many tests define 'module Main' or 'module Helper'
   with different definitions.

2. HomePackageTable (HPT), stored per home unit in 'ue_home_unit_graph'.
   In CompManager mode, GHC looks up home-unit modules in HPT and asserts that
   home-unit modules never enter EPS.

To keep EPS warm across all requests while preventing home-unit collisions:
- Every request runs in 'CompManager' mode with 'NoLink', sharing 'baseHscEnv's
  'NameCache' and 'ExternalUnitCache' (EPS). External packages such as 'base' and
  'ghc-internal' are parsed and hydrated once per daemon.
- Every request receives a fresh, empty 'HomePackageTable' and a fresh 'FinderCache'.
- Before calling 'compileOne'', 'populateRequestHpt' resolves the target module's
  transitive home-unit imports using the request's own '-i' and '-hidir' paths.
- Resolved home-unit interfaces are served from 'wsHomeModCache', which is keyed by
  '(UnitId, canonicalHiPath)' and validated against on-disk '(mtime, fileSize)'.
  Different directories or modified '.hi' files never collide, while multi-module
  chains reuse already-hydrated 'HomeModInfo' values directly from memory.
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

-- | Cached home-unit module interface and hydrated details, validated by file stat.
data CachedHomeMod = CachedHomeMod
  { chmInfo :: !HomeModInfo
  , chmMtime :: !UTCTime
  , chmSize :: !Integer
  }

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
  , wsHomeModCache :: !(TVar (Map (UnitId, FilePath) CachedHomeMod))
  , wsInterp :: !(TVar (Maybe Interp))
  , wsInitialEnv :: !(Map String (Maybe String))
  , wsScanner :: !DependencyScanner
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
  wsUnitLock <- newMVar emptyUnitDbCache
  wsUnitCache <- newTVarIO Map.empty
  wsHomeModCache <- newTVarIO Map.empty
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
      , wsHomeModCache
      , wsInterp
      , wsInitialEnv
      , wsScanner
      , wsGate
      }

applyProcessContext :: Map String (Maybe String) -> ProcessContext -> IO ()
applyProcessContext initialDefaults ProcessContext {pcCwd, pcEnv} = do
  setCurrentDirectory pcCwd
  let reqMap = Map.fromList pcEnv
  forM_ (Map.toList initialDefaults) \(k, mbDefault) ->
    case Map.lookup k reqMap of
      Just val -> setEnv k val
      Nothing -> maybe (unsetEnv k) (setEnv k) mbDefault
  forM_ pcEnv \(k, v) ->
    unless (Map.member k initialDefaults) do
      setEnv k v

withCohortGate :: WorkerState -> ProcessContext -> Bool -> IO a -> IO a
withCohortGate ws ctx wantExclusive action =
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
                applyProcessContext ws.wsInitialEnv ctx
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

statInterfaceFile :: FilePath -> IO (Maybe (FilePath, UTCTime, Integer))
statInterfaceFile path = do
  exists <- doesFileExist path
  if not exists
    then pure Nothing
    else do
      res <- try @IOError do
        canon <- canonicalizePath path
        mtime <- getModificationTime canon
        sz <- getFileSize canon
        pure (canon, mtime, sz)
      pure (either (const Nothing) Just res)

-- | Populate @reqHpt@ in dependency post-order with all reachable home-unit
-- interfaces for @summary@. See Note [External EPS vs Per-Request HPT].
populateRequestHpt ::
  WorkerState ->
  HscEnv ->
  ModSummary ->
  IO HscEnv
populateRequestHpt ws reqHscEnv0 summary = do
  let uid = homeUnitId_ (hsc_dflags reqHscEnv0)
      targetMod = ms_mod summary
      targetIsBoot = isBootSummary summary
      hpt = hsc_HPT reqHscEnv0

  visitedRef <- newIORef (Set.empty :: Set (ModuleName, IsBootInterface))
  hasBootDepsRef <- newIORef False

  let loadDep :: ModuleName -> IsBootInterface -> PkgQual -> IO ()
      loadDep modName isBoot pkgQual = do
        visited <- readIORefCompat visitedRef
        unless (Set.member (modName, isBoot) visited) do
          writeIORefCompat visitedRef (Set.insert (modName, isBoot) visited)
          findRes <- findImportedHomeModule reqHscEnv0 modName pkgQual
          case findRes of
            Found modLoc foundMod
              | moduleUnitId foundMod == uid
              , not (foundMod == targetMod && isBoot == NotBoot && targetIsBoot == NotBoot) -> do
                  let rawHiPath
                        | isBoot == IsBoot = ml_hi_file modLoc ++ "-boot"
                        | otherwise = ml_hi_file modLoc
                  mbStat <- statInterfaceFile rawHiPath
                  for_ mbStat \(canonHi, mtime, sz) -> do
                    cachedMap <- atomically (readTVar ws.wsHomeModCache)
                    case Map.lookup (uid, canonHi) cachedMap of
                      Just CachedHomeMod {chmInfo, chmMtime, chmSize}
                        | chmMtime == mtime
                        , chmSize == sz
                        , mi_module (hm_iface chmInfo) == foundMod
                        , mi_boot (hm_iface chmInfo) == isBoot -> do
                            loadTransitiveDeps uid (hm_iface chmInfo)
                            unless (Set.null (dep_boot_mods (mi_deps (hm_iface chmInfo)))) do
                              writeIORefCompat hasBootDepsRef True
                            insertIfCompatible hpt isBoot chmInfo
                      _ -> do
                        eIface <-
                          try @SomeException $
                            readBinIface
                              (targetProfile (hsc_dflags reqHscEnv0))
                              (hsc_NC reqHscEnv0)
                              IgnoreHiWay
                              QuietBinIFace
                              canonHi
                        case eIface of
                          Right iface
                            | mi_module iface == foundMod
                            , mi_boot iface == isBoot -> do
                                loadTransitiveDeps uid iface
                                unless (Set.null (dep_boot_mods (mi_deps iface))) do
                                  writeIORefCompat hasBootDepsRef True
                                details <- initModDetails reqHscEnv0 iface
                                !linkable <- loadByteCodeCompat reqHscEnv0 modLoc iface details
                                let !hmi = HomeModInfo iface details linkable
                                atomically $
                                  modifyTVar'
                                    ws.wsHomeModCache
                                    (Map.insert (uid, canonHi) (CachedHomeMod hmi mtime sz))
                                insertIfCompatible hpt isBoot hmi
                          _ -> pure ()
            _ -> pure ()

      loadTransitiveDeps :: UnitId -> ModIface -> IO ()
      loadTransitiveDeps homeUid iface = do
        let deps = mi_deps iface
        forM_ (Set.toList (dep_direct_mods deps)) \(_lvl, depUid, GWIB depName depBoot) ->
          when (depUid == homeUid) do
            loadDep depName depBoot NoPkgQual
        forM_ (dep_orphs deps ++ dep_finsts deps) \depMod ->
          when (moduleUnitId depMod == homeUid) do
            loadDep (moduleName depMod) NotBoot NoPkgQual

      insertIfCompatible :: HomePackageTable -> IsBootInterface -> HomeModInfo -> IO ()
      insertIfCompatible hptTbl isBoot hmi = do
        existing <- lookupHpt hptTbl (moduleName (mi_module (hm_iface hmi)))
        case existing of
          -- Never overwrite a full NotBoot module in HPT with its IsBoot stub.
          Just prev | mi_boot (hm_iface prev) == NotBoot && isBoot == IsBoot -> pure ()
          _ -> addHomeModInfoToHpt hmi hptTbl

  forM_ (summaryDirectImports summary) \(modName, isBoot, pkgQual) ->
    loadDep modName isBoot pkgQual

  hasBootDeps <- readIORefCompat hasBootDepsRef
  if not hasBootDeps && targetIsBoot == NotBoot
    then pure reqHscEnv0
    else do
      -- Rehydrate with a knot variable when hs-boot loops are present.
      knotRef <- newIORef emptyNameEnv
      let reqHscEnvKnot =
            reqHscEnv0
              { hsc_type_env_vars = knotVarsFromModuleEnv (mkModuleEnv [(targetMod, knotRef)])
              }
      visited <- readIORefCompat visitedRef
      forM_ (Set.toList visited) \(modName, _boot) -> do
        mbHmi <- lookupHpt hpt modName
        for_ mbHmi \hmi -> do
          details' <- initModDetails reqHscEnvKnot (hm_iface hmi)
          addHomeModInfoToHpt (hmi {hm_details = details'}) hpt
      pure reqHscEnvKnot
  where
    readIORefCompat = readIORef
    writeIORefCompat = writeIORef

recordCompiledHomeMod :: WorkerState -> UnitId -> ModSummary -> HomeModInfo -> IO ()
recordCompiledHomeMod ws uid summary hmi = do
  let hiPath = ml_hi_file (ms_location summary)
  mbStat <- statInterfaceFile hiPath
  for_ mbStat \(canonHi, mtime, sz) ->
    atomically $
      modifyTVar'
        ws.wsHomeModCache
        (Map.insert (uid, canonHi) (CachedHomeMod hmi mtime sz))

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
  withCohortGate ws ctx wantExcl do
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
  let baseEnv = ws.wsBaseEnv
      dflags0 =
        (hsc_dflags baseEnv)
          { ghcMode = CompManager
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
        srcFile <- case srcs of
          [(s, Nothing)] -> pure s
          [(s, Just _)] -> pure s
          [] -> throwIO (UsageError "no input files")
          _ -> throwIO (UsageError "multiple input files in single-module worker")

        (unitState, homeUnit, dflags4) <- ensureCachedUnit ws logger2 cwd envPairs dflags2

        reqHpt <- emptyHomePackageTable
        reqFc <- initFinderCache
        mbCachedInterp <- atomically (readTVar ws.wsInterp)
        dbCacheSnap <- readMVar ws.wsUnitLock

        let uid = homeUnitId_ dflags4
            hue = mkHomeUnitEnvCompat dbCacheSnap unitState dflags4 reqHpt homeUnit
            hug = HUG.unitEnv_singleton uid hue
            unitEnv = mkRequestUnitEnv baseEnv uid hug dflags4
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
          Just _ -> pure seedEnv
          Nothing -> do
            sessRef <- newIORef seedEnv
            unGhc (setTopSessionDynFlags dflags4) (Session sessRef)
            envWithInterp <- readIORef sessRef
            when (isJust (hsc_interp envWithInterp)) do
              atomically $ modifyTVar' ws.wsInterp (<|> hsc_interp envWithInterp)
            pure envWithInterp

        eSumm <- summariseSource reqHscEnv0 srcFile
        summary <- case eSumm of
          Right ms -> pure ms
          Left errs -> do
            printMessages logger2 printCfg diagOpts errs
            throwIO (ExitFailure 1)

        -- If the module enables TemplateHaskell inside OPTIONS_GHC/LANGUAGE pragma,
        -- ensure an interpreter is initialized when needed.
        let msFlags = ms_hspp_opts summary
        reqHscEnv1 <- populateRequestHpt ws reqHscEnv0 summary
        let messager hscEnv _modIdx recomp _node = oneShotMsg (hsc_logger hscEnv) recomp

        hmi <-
          compileOne'
            (Just messager)
            reqHscEnv1
            summary
            1
            1
            Nothing
            (HomeModLinkable Nothing Nothing)

        when (isJust (hsc_interp reqHscEnv1)) do
          atomically $ modifyTVar' ws.wsInterp (<|> hsc_interp reqHscEnv1)
        let _ = xopt LangExt.TemplateHaskell msFlags

        recordCompiledHomeMod ws uid summary hmi
        dumpFinalFastStringStats (hsc_logger reqHscEnv1)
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
