{-# LANGUAGE CPP #-}

-- | Inputs to GHC's default package database and package environment search.
#if MIN_VERSION_ghc(10,1,0) && !MIN_VERSION_ghc(10,2,0)
module CliWorker.DependencyPackages (
  packageInputs,
) where
#else
module CliWorker.DependencyPackages () where
#endif

#if MIN_VERSION_ghc(10,1,0) && !MIN_VERSION_ghc(10,2,0)
import Control.Applicative ((<|>))
import Control.Monad.Trans.Maybe (runMaybeT)
import GHC.Driver.Session (DynFlags (..), PackageDBFlag (..), PkgDbRef (..), programName, versionedAppDir, versionedFilePath)
import GHC.Platform (platformArchOS)
import System.Directory (doesDirectoryExist, doesFileExist, getHomeDirectory)
import System.Environment (lookupEnv)
import System.FilePath ((</>), (<.>), takeDirectory)

-- | Return the user package cache paths that the scan must validate. Delegate
-- active environment files to GHC so their flags and messages remain intact.
packageInputs :: FilePath -> DynFlags -> IO (Maybe [FilePath])
packageInputs cwd flags = do
  env <- lookupEnv "GHC_ENVIRONMENT"
  let selection = packageEnv flags <|> env
      platform = platformArchOS (targetPlatform flags)
      dbFlags = packageDBFlags flags
      userDb = NoUserPackageDB `notElem` dbFlags || PackageDB UserPkgDb `elem` dbFlags
  if selection == Just "-" && not userDb
    then pure (Just [])
    else do
      app <- runMaybeT (versionedAppDir (programName flags) platform)
      activeEnv <- case selection of
        Just name -> pure (name /= "-")
        Nothing -> do
          home <- getHomeDirectory
          let ancestors dir
                | dir == home || takeDirectory dir == dir = []
                | otherwise = dir : ancestors (takeDirectory dir)
              local = ".ghc.environment" <.> versionedFilePath platform
              candidates = map (</> local) (ancestors cwd) ++ [dir </> "environments/default" | Just dir <- [app]]
          or <$> traverse doesFileExist candidates
      case (activeEnv, userDb, app) of
        (True, _, _) -> pure Nothing
        (False, True, Just dir) -> do
          let database = dir </> "package.conf.d"
              cache = database </> "package.cache"
          present <- doesDirectoryExist database
          cached <- doesFileExist cache
          pure (if present && not cached then Nothing else Just [cache])
        _ -> pure (Just [])
#endif
