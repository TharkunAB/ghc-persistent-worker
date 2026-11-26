{-# LANGUAGE CPP #-}
{-# LANGUAGE PatternSynonyms #-}

-- | Compatibility layer across GHC 9.14 and GHC 10.1 internal driver APIs.
module CliWorker.Compat (
  UnitDbCache,
  emptyUnitDbCache,
  initFreshUnits,
  mkRequestUnitEnv,
  mkHomeUnitEnvCompat,
  summariseSource,
  summaryDirectImports,
  findImportedHomeModule,
  applyOutputLocations,
  mkHiOnlyLocation,
  loadByteCodeCompat,
) where

import Data.Maybe (fromMaybe)
import Data.Set qualified as Set
import GHC (
  DynFlags (..),
  GhcException (..),
  IsBootInterface (..),
  ModIface,
  ModSummary (..),
  ModuleName,
  PkgQual,
  targetPlatform,
 )
import GHC.Driver.DynFlags (isNoLink)
import GHC.Driver.Env (HscEnv (..), hsc_home_unit)
import GHC.Driver.Errors.Types (GhcMessage (..))
import GHC.Platform.Constants (PlatformConstants)
import GHC.Types.Error (Messages)
import GHC.Types.SrcLoc (unLoc)
import GHC.Unit.Env (HomeUnitGraph, UnitEnv (..))
import GHC.Unit.Finder (FindResult, findImportedModule, findObjectLinkableMaybe)
import GHC.Unit.Home (HomeUnit)
import GHC.Unit.Home.Graph qualified as HUG
import GHC.Unit.Home.ModInfo (HomeModLinkable (..))
import GHC.Unit.Home.PackageTable (HomePackageTable)
import GHC.Unit.Module.Graph (emptyMG)
import GHC.Unit.Module.Location (ModLocation (..))
import GHC.Unit.Module.ModDetails (ModDetails)
import GHC.Unit.State (UnitState, initUnits)
import GHC.Unit.Types (UnitId)
import GHC.Utils.Logger (Logger)
import GHC.Utils.Panic (throwGhcExceptionIO)
import System.FilePath ((-<.>))
import System.OsPath (unsafeEncodeUtf)

#if MIN_VERSION_GLASGOW_HASKELL(9,15,0,0)
import GHC (ModIface_ (mi_module))
import GHC.Driver.Downsweep (
  SummariseResult (..),
  defaultSourceFileOptions,
  summariseSourceFile,
 )
import GHC.Driver.Env (hscUIC)
import GHC.Types.UnresolvedImport (UnresolvedImport (..))
import GHC.Unit.Finder (ModuleLookupScope (LookupUser), runFinderM)
#else
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Time (getCurrentTime)
import GHC (ModIface_ (mi_module, mi_simplified_core))
import GHC.Driver.Main (initWholeCoreBindings)
import GHC.Driver.Make (summariseFile)
import GHC.Driver.Session (augmentByWorkingDirectory)
import GHC.Linker.Types (Linkable (..), LinkablePart (..))
import GHC.Types.PkgQual (PkgQual (NoPkgQual))
import GHC.Unit.Module.ModIface (mi_sc_extra_decls, mi_sc_foreign)
import GHC.Unit.Module.WholeCoreBindings (WholeCoreBindings (..))
import GHC.Unit.State (UnitDatabase)
import System.Directory (doesFileExist)
#endif

-- | Cached external package databases for GHC versions without 'UnitIndexCache'.
#if MIN_VERSION_GLASGOW_HASKELL(9,15,0,0)
data UnitDbCache = UnitDbCache

-- | Initial empty database cache.
emptyUnitDbCache :: UnitDbCache
emptyUnitDbCache = UnitDbCache

-- | Initialize a 'UnitState' and 'HomeUnit' for a single home unit.
initFreshUnits ::
  Logger ->
  HscEnv ->
  UnitDbCache ->
  DynFlags ->
  IO (UnitDbCache, UnitState, HomeUnit, Maybe PlatformConstants)
initFreshUnits logger baseEnv UnitDbCache dflags = do
  let homeIds = Set.singleton (homeUnitId_ dflags)
  (us, hu, mconstants) <- initUnits logger dflags (hscUIC baseEnv) homeIds
  pure (UnitDbCache, us, hu, mconstants)

-- | Build a per-request 'UnitEnv' that shares @ue_eps@ and @ue_uic@ with @baseEnv@.
mkRequestUnitEnv :: HscEnv -> UnitId -> HomeUnitGraph -> DynFlags -> UnitEnv
mkRequestUnitEnv baseEnv uid hug dflags =
  UnitEnv
    { ue_eps = ue_eps (hsc_unit_env baseEnv)
    , ue_current_unit = uid
    , ue_module_graph = emptyMG
    , ue_home_unit_graph = hug
    , ue_platform = targetPlatform dflags
    , ue_namever = ghcNameVersion dflags
    , ue_uic = ue_uic (hsc_unit_env baseEnv)
    }

-- | Build a per-request 'HUG.HomeUnitEnv' across GHC 9.14 and 10.1.
mkHomeUnitEnvCompat ::
  UnitDbCache ->
  UnitState ->
  DynFlags ->
  HomePackageTable ->
  HomeUnit ->
  HUG.HomeUnitEnv
mkHomeUnitEnvCompat UnitDbCache us dflags hpt hu =
  HUG.HomeUnitEnv
    { HUG.homeUnitEnv_units = us
    , HUG.homeUnitEnv_dflags = dflags
    , HUG.homeUnitEnv_hpt = hpt
    , HUG.homeUnitEnv_home_unit = Just hu
    }

-- | Preprocess and parse the module header of @srcFile@ into a 'ModSummary'.
summariseSource :: HscEnv -> FilePath -> IO (Either (Messages GhcMessage) ModSummary)
summariseSource hsc_env srcFile = do
  res <-
    summariseSourceFile
      hsc_env
      (hsc_home_unit hsc_env)
      defaultSourceFileOptions
      (unsafeEncodeUtf srcFile)
  case res of
    SummariseFound ms -> pure (Right (applyOutputLocations (hsc_dflags hsc_env) ms))
    SummariseFailed errs -> pure (Left (GhcDriverMessage <$> errs))
    SummariseNotThere ->
      throwGhcExceptionIO (CmdLineError ("does not exist: " ++ srcFile))

-- | Extract all direct module imports from a 'ModSummary'.
summaryDirectImports :: ModSummary -> [(ModuleName, IsBootInterface, PkgQual)]
summaryDirectImports ms =
  [ (ui_mod_name ui, ui_boot ui, ui_pkg_qual ui)
  | locUi <- ms_textual_imps ms
  , let ui = unLoc locUi
  ]

-- | Resolve a user import using the request 'HscEnv' finder configuration.
findImportedHomeModule :: HscEnv -> ModuleName -> PkgQual -> IO FindResult
findImportedHomeModule hsc_env modName pkgQual =
  runFinderM (findImportedModule hsc_env LookupUser modName pkgQual)

-- | Construct a minimal 'ModLocation' pointing to @hiPath@ for bytecode loading.
mkHiOnlyLocation :: FilePath -> ModLocation
mkHiOnlyLocation hiPath =
  let osp = unsafeEncodeUtf hiPath
   in OsPathModLocation
        { ml_hs_file_ospath = Nothing
        , ml_hi_file_ospath = osp
        , ml_dyn_hi_file_ospath = osp
        , ml_obj_file_ospath = osp
        , ml_dyn_obj_file_ospath = osp
        , ml_hie_file_ospath = osp
        , ml_bytecode_file_ospath = osp
        }

-- | Hydrate object linkables from an interface and 'ModLocation'.
loadByteCodeCompat :: HscEnv -> ModLocation -> ModIface -> ModDetails -> IO HomeModLinkable
loadByteCodeCompat _hsc_env modLoc iface _details = do
  mbObj <- findObjectLinkableMaybe (mi_module iface) modLoc
  pure (HomeModLinkable {homeMod_bytecode = Nothing, homeMod_object = mbObj})

#else

newtype UnitDbCache = UnitDbCache (Maybe [UnitDatabase UnitId])

-- | Initial empty database cache.
emptyUnitDbCache :: UnitDbCache
emptyUnitDbCache = UnitDbCache Nothing

-- | Initialize a 'UnitState' and 'HomeUnit' for a single home unit.
initFreshUnits ::
  Logger ->
  HscEnv ->
  UnitDbCache ->
  DynFlags ->
  IO (UnitDbCache, UnitState, HomeUnit, Maybe PlatformConstants)
initFreshUnits logger _baseEnv (UnitDbCache mbDbs) dflags = do
  let homeIds = Set.singleton (homeUnitId_ dflags)
  (dbs, us, hu, mconstants) <- initUnits logger dflags mbDbs homeIds
  pure (UnitDbCache (Just dbs), us, hu, mconstants)

-- | Build a per-request 'UnitEnv' that shares @ue_eps@ with @baseEnv@.
mkRequestUnitEnv :: HscEnv -> UnitId -> HomeUnitGraph -> DynFlags -> UnitEnv
mkRequestUnitEnv baseEnv uid hug dflags =
  UnitEnv
    { ue_eps = ue_eps (hsc_unit_env baseEnv)
    , ue_current_unit = uid
    , ue_module_graph = emptyMG
    , ue_home_unit_graph = hug
    , ue_platform = targetPlatform dflags
    , ue_namever = ghcNameVersion dflags
    }

-- | Build a per-request 'HUG.HomeUnitEnv' across GHC 9.14 and 10.1.
mkHomeUnitEnvCompat ::
  UnitDbCache ->
  UnitState ->
  DynFlags ->
  HomePackageTable ->
  HomeUnit ->
  HUG.HomeUnitEnv
mkHomeUnitEnvCompat (UnitDbCache mbDbs) us dflags hpt hu =
  HUG.HomeUnitEnv
    { HUG.homeUnitEnv_units = us
    , HUG.homeUnitEnv_unit_dbs = mbDbs
    , HUG.homeUnitEnv_dflags = dflags
    , HUG.homeUnitEnv_hpt = hpt
    , HUG.homeUnitEnv_home_unit = Just hu
    }

-- | Preprocess and parse the module header of @srcFile@ into a 'ModSummary'.
summariseSource :: HscEnv -> FilePath -> IO (Either (Messages GhcMessage) ModSummary)
summariseSource hsc_env srcFile = do
  let dflags = hsc_dflags hsc_env
      offsetFile = augmentByWorkingDirectory dflags srcFile
  exists <- doesFileExist offsetFile
  if not exists
    then throwGhcExceptionIO (CmdLineError ("does not exist: " ++ offsetFile))
    else do
      res <- summariseFile hsc_env (hsc_home_unit hsc_env) mempty srcFile Nothing Nothing
      pure case res of
        Right ms -> Right (applyOutputLocations dflags ms)
        Left errs -> Left (GhcDriverMessage <$> errs)

-- | Extract all direct module imports from a 'ModSummary'.
summaryDirectImports :: ModSummary -> [(ModuleName, IsBootInterface, PkgQual)]
summaryDirectImports ms =
  [(unLoc m, IsBoot, NoPkgQual) | m <- ms_srcimps ms]
    ++ [(unLoc m, NotBoot, pq) | (_, pq, m) <- ms_textual_imps ms]

-- | Resolve a user import using the request 'HscEnv' finder configuration.
findImportedHomeModule :: HscEnv -> ModuleName -> PkgQual -> IO FindResult
findImportedHomeModule = findImportedModule

-- | Construct a minimal 'ModLocation' pointing to @hiPath@ for bytecode loading.
mkHiOnlyLocation :: FilePath -> ModLocation
mkHiOnlyLocation hiPath =
  let osp = unsafeEncodeUtf hiPath
   in OsPathModLocation
        { ml_hs_file_ospath = Nothing
        , ml_hi_file_ospath = osp
        , ml_dyn_hi_file_ospath = osp
        , ml_obj_file_ospath = osp
        , ml_dyn_obj_file_ospath = osp
        , ml_hie_file_ospath = osp
        }

-- | Hydrate object/whole-core linkables from an interface and 'ModLocation'.
loadByteCodeCompat :: HscEnv -> ModLocation -> ModIface -> ModDetails -> IO HomeModLinkable
loadByteCodeCompat hsc_env modLoc iface details = do
  mbObj <- findObjectLinkableMaybe (mi_module iface) modLoc
  mbBco <- case mi_simplified_core iface of
    Nothing -> pure Nothing
    Just sc -> do
      now <- getCurrentTime
      let wcb =
            WholeCoreBindings
              { wcb_bindings = mi_sc_extra_decls sc
              , wcb_module = mi_module iface
              , wcb_mod_location = modLoc
              , wcb_foreign = mi_sc_foreign sc
              }
          rawLinkable = Linkable now (mi_module iface) (CoreBindings wcb :| [])
      Just <$> initWholeCoreBindings hsc_env iface details rawLinkable
  pure (HomeModLinkable {homeMod_object = mbObj, homeMod_bytecode = mbBco})

#endif

-- | Apply @-ohi@, @-dynohi@, @-o@, and @-dyno@ overrides to a 'ModSummary'
-- identically to @mkOneShotModLocation@ in @GHC.Driver.Pipeline.Execute@.
applyOutputLocations :: DynFlags -> ModSummary -> ModSummary
applyOutputLocations dflags summ =
  summ {ms_location = loc4}
  where
    loc0 :: ModLocation
    loc0 = ms_location summ

    loc1 = case outputHi dflags of
      Just fn -> loc0 {ml_hi_file_ospath = unsafeEncodeUtf fn}
      Nothing -> loc0

    loc2 = case dynOutputHi dflags of
      Just fn -> loc1 {ml_dyn_hi_file_ospath = unsafeEncodeUtf fn}
      Nothing -> loc1

    loc4
      | Just ofile <- outputFile_ dflags
      , isNoLink (ghcLink dflags) =
          let dynOfile = fromMaybe (ofile -<.> dynObjectSuf_ dflags) (dynOutputFile_ dflags)
           in loc2
                { ml_obj_file_ospath = unsafeEncodeUtf ofile
                , ml_dyn_obj_file_ospath = unsafeEncodeUtf dynOfile
                }
      | Just dynOfile <- dynOutputFile_ dflags =
          loc2 {ml_dyn_obj_file_ospath = unsafeEncodeUtf dynOfile}
      | otherwise = loc2
