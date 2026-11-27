{-# LANGUAGE CPP #-}
{-# LANGUAGE OverloadedStrings #-}

-- | File and toolchain inputs to a cached Makefile dependency scan.
#if MIN_VERSION_ghc(10,1,0) && !MIN_VERSION_ghc(10,2,0)
module CliWorker.DependencyInputs (DependencyInputs, refreshDependencyInputs, changedDependencyInputs, discoveredInputsPredateScan, globalPackageCacheStamp, matchesGlobalPackageCacheStamp, sameGlobalDependencyInputs) where
#else
module CliWorker.DependencyInputs () where
#endif

#if MIN_VERSION_ghc(10,1,0) && !MIN_VERSION_ghc(10,2,0)
import CliWorker.DependencyPackages (packageInputs)
import Control.Exception (bracket, evaluate, try)
import Control.Monad (guard, (>=>))
import Data.ByteString.Char8 qualified as BS
import Data.Char (toLower)
import Data.List (isPrefixOf, isSuffixOf, stripPrefix)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, isJust, maybeToList)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Time.Clock.POSIX (POSIXTime)
import GHC.Data.StringBuffer (hGetStringBuffer)
import GHC.Driver.Config.Parser (initParserOpts, supportedLanguagePragmas)
import GHC.Driver.IncludeSpecs (flattenIncludes)
import GHC.Driver.Session (
  DynFlags (..),
  PackageDBFlag (..),
  PkgDbRef (..),
  globalPackageDatabasePath,
  pgm_L,
  pgm_P,
  programName,
  showOpt,
  topDir,
  xopt,
 )
import GHC.LanguageExtensions.Type qualified as LangExt
import GHC.Parser.Header (getOptions)
import GHC.Platform (platformArchOS)
import GHC.Unit.External.Database (UnitDbConfig (..), getUnitDbRefs)
import GHC.Types.SourceError (SourceError, initSourceErrorContext)
import GHC.Types.SrcLoc (unLoc)
import System.Directory (canonicalizePath, findExecutable, makeAbsolute)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (ExitSuccess))
import System.FilePath (isAbsolute, normalise, takeDirectory, (</>))
import System.IO.Error (isDoesNotExistError, tryIOError)
import System.OsPath (decodeFS)
import System.Posix.Files (
  FileStatus,
  deviceID,
  fileID,
  fileSize,
  getFdStatus,
  getFileStatus,
  isRegularFile,
  modificationTimeHiRes,
  statusChangeTimeHiRes,
 )
import System.Posix.IO (OpenFileFlags (nonBlock), OpenMode (ReadOnly), closeFd, defaultFileFlags, openFd)
import System.Posix.IO.ByteString qualified as Posix
import System.Posix.Types (DeviceID, FileID, FileOffset)
import System.Process (readProcessWithExitCode)

-- | Reusable inputs for one dependency-scan configuration. Failed validation
-- for a source or header affects only modules whose CPP consumes that file.
data DependencyInputs = DependencyInputs
  [String]
  [(FilePath, FileStamp)]
  PackageCache
  (Map.Map FilePath (Maybe [(FilePath, FileStamp)]))
  (Map.Map (FilePath, Bool) FilePlan)
  deriving stock (Eq)

data FileStamp = Missing | Present POSIXTime DeviceID FileID FileOffset POSIXTime
  deriving stock (Eq)

{- Note [Reusing a dependency scan after ghc-pkg recache]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Hadrian runs ghc-pkg recache after it copies a rebuilt library. The new
package.cache can have the same bytes as its predecessor. Between requests,
samePackageCache accepts this replacement when it can compare both files.
It retains at most 1 MiB per prepared graph. Larger files use their stamps.

Within a request, compare physical stamps before loading package state and
across all input snapshots. A replacement during the scan can otherwise
associate dependency rows with package state from a different file.
-}

-- | Identity of the implicit global package cache for this scan.
data GlobalPackageCacheStamp
  = InactiveGlobalPackageCache
  | ActiveGlobalPackageCache !FilePath !FileStamp
  deriving stock (Eq)

-- | File stamp and optional contents of GHC's global package cache.
data PackageCache = PackageCache !GlobalPackageCacheStamp !(Maybe BS.ByteString)
  deriving stock (Eq)

-- | Observe the implicit global cache before GHC loads its package state.
globalPackageCacheStamp :: DynFlags -> IO (Maybe GlobalPackageCacheStamp)
globalPackageCacheStamp dflags = do
  path <- normalise <$> makeAbsolute (globalPackageDatabasePath dflags </> "package.cache")
  inactive <- either (const False) id <$> tryIOError (globalPackageCacheInactive dflags path)
  if inactive
    then pure (Just InactiveGlobalPackageCache)
    else fmap (ActiveGlobalPackageCache path) <$> stamp path

-- | Confirm the snapshot describes the package state GHC just loaded.
matchesGlobalPackageCacheStamp :: Maybe GlobalPackageCacheStamp -> DependencyInputs -> Bool
matchesGlobalPackageCacheStamp before (DependencyInputs _ _ (PackageCache current _) _ _) =
  before == Just current

-- | Keep global configuration physically unchanged across all snapshots
-- from one scan, even when the final snapshot discovers additional files.
sameGlobalDependencyInputs :: DependencyInputs -> DependencyInputs -> Bool
sameGlobalDependencyInputs (DependencyInputs identity flags cache _ _) (DependencyInputs identity' flags' cache' _ _) =
  identity == identity' && flags == flags' && cache == cache'

{- Note [Inactive global package database]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Hadrian scans with an explicit in-place package DB and can disable the
implicit installed DB. The installed package may be recopied and recached
after every link. In that case its cache is unrelated to the scan.

Use GHC's effective DB stack for the decision. Keep observing the global
cache when an explicit DB resolves to the same cache file. Keep all existing
explicit DB stamps. Restrict the exception to requests with an explicit
disabled package environment, no user DB, and no package path override.
-}

globalPackageCacheInactive :: DynFlags -> FilePath -> IO Bool
globalPackageCacheInactive dflags cachePath
  | packageEnv dflags /= Just "-" = pure False
  | otherwise = do
      packagePath <- lookupEnv "GHC_PACKAGE_PATH"
      case packagePath of
        Just _ -> pure False
        Nothing -> do
          refs <- getUnitDbRefs UnitDbConfig
            { unitDbConfigFlagsDB = packageDBFlags dflags
            , unitDbConfigProgramName = programName dflags
            , unitDbConfigDBName = "package.conf.d"
            , unitDbConfigPlatformArchOS = platformArchOS (targetPlatform dflags)
            , unitDbConfigGlobalDB = globalPackageDatabasePath dflags
            , unitDbConfigGHCDir = topDir dflags
            }
          if any (`elem` refs) [GlobalPkgDb, UserPkgDb]
            then pure False
            else do
              global <- canonicalizePath cachePath
              globalStamp <- stamp cachePath
              aliases <- traverse (decodeFS >=> matches global globalStamp) [db | PkgDbPath db <- refs]
              pure (not (or aliases))
  where
    matches global globalStamp db = do
      let path = db </> "package.cache"
      alias <- canonicalizePath path
      aliasStamp <- stamp path
      pure (alias == global || sameIdentity globalStamp aliasStamp)
    sameIdentity (Just (Present _ dev inode _ _)) (Just (Present _ dev' inode' _ _)) =
      dev == dev' && inode == inode'
    sameIdentity _ _ = False

-- | Compare caches between requests. See Note [Reusing a dependency scan after ghc-pkg recache].
samePackageCache :: PackageCache -> PackageCache -> Bool
samePackageCache (PackageCache before old) (PackageCache after new) =
  before == after || case (before, after, old, new) of
    (ActiveGlobalPackageCache path _, ActiveGlobalPackageCache path' _, Just a, Just b) ->
      path == path' && a == b
    _ -> False

-- | Read the same regular file that supplied the path stamp. A short read,
-- replacement, or oversized cache leaves only the physical stamp usable.
packageCacheBytes :: FilePath -> FileStamp -> IO (Maybe BS.ByteString)
packageCacheBytes path expected@(Present _ _ _ size _)
  | size >= 0, size <= 1024 * 1024 = do
      readResult <- tryIOError $ bracket (openFd path ReadOnly defaultFileFlags{nonBlock = True}) closeFd $ \fd -> do
        before <- regularFileStamp <$> getFdStatus fd
        if before /= Just expected
          then pure Nothing
          else do
            bytes <- Posix.fdRead fd (fromIntegral size + 1)
            after <- regularFileStamp <$> getFdStatus fd
            current <- stamp path
            pure (bytes <$ guard (BS.length bytes == fromIntegral size && before == after && current == before))
      pure (either (const Nothing) id readResult)
packageCacheBytes _ _ = pure Nothing

-- | Sorted, unique candidate paths for a file in its source or header role.
-- The candidate files are inspected even when the owning file is unchanged.
data FilePlan = FilePlan (Maybe FileStamp) (Maybe [FilePath])
  deriving stock (Eq)

-- | Check files that had no stamp before GHC read them. A whole-second
-- timestamp must precede the second in which the scan started.
discoveredInputsPredateScan :: POSIXTime -> DependencyInputs -> DependencyInputs -> Bool
discoveredInputsPredateScan started (DependencyInputs _ _ _ _ before) (DependencyInputs _ _ _ _ after) =
  all predates (Map.difference after before)
  where
    predates (FilePlan (Just (Present changed _ _ _ _)) _)
      | changed == fromInteger (floor changed) = floor changed < (floor started :: Integer)
      | otherwise = changed < started
    predates _ = False

-- | Return source and header keys whose stamps changed. A global change
-- (for example, a package registration) invalidates the whole graph.
changedDependencyInputs :: DependencyInputs -> DependencyInputs -> Maybe (Set FilePath)
changedDependencyInputs (DependencyInputs args files db previous _) (DependencyInputs args' files' db' current _)
  | args /= args' || files /= files' || not (samePackageCache db db') = Nothing
  | otherwise =
      Just $
        Set.filter changed (Map.keysSet previous `Set.union` Map.keysSet current)
  where
    changed path = case (Map.lookup path previous, Map.lookup path current) of
      (Just (Just old), Just (Just new)) -> old /= new
      _ -> True

-- | Snapshot the inputs that GHC's source hashes cannot validate. Unchanged
-- files reuse the previous scan's include queries, including absent candidates.
-- The caller supplies the active package include paths and actual CPP inputs.
refreshDependencyInputs ::
  Maybe DependencyInputs ->
  FilePath ->
  [String] ->
  DynFlags ->
  [FilePath] ->
  [FilePath] ->
  [FilePath] ->
  IO (Maybe DependencyInputs)
refreshDependencyInputs prior cwd argv dflags sources packageIncludes cppInputs =
  either (const Nothing) id <$> try @IOError readInputs
  where
    absolute name
      | isAbsolute name = normalise name
      | otherwise = normalise (cwd </> name)

    readInputs
      | not (safeRequest argv dflags) = pure Nothing
      | otherwise = do
          env <- mapM lookupEnv compilerEnvironment
          extraPackagePath <- lookupEnv "GHC_PACKAGE_PATH"
          compiler <- readCppConfig dflags
          packageFiles <- packageInputs cwd dflags
          packageDbs <- traverse decodeFS [db | PackageDB (PkgDbPath db) <- packageDBFlags dflags]
          unlit <- unlitInputs dflags sources
          case (extraPackagePath, compiler, cppFlagIncludes (cppArguments argv), packageFiles, unlit) of
            (Nothing, Just (toolFiles, systemIncludes), Just forcedIncludes, Just packagePaths, Just unlitPaths) -> do
              let includeRoots =
                    unique $
                      map absolute
                        (flattenIncludes (includePaths dflags) ++ packageIncludes ++ systemIncludes)
                  candidates file = map absolute (candidatePaths includeRoots (Just cwd) file)
                  allInputs =
                    unique ((,False) . normalise <$> sources) ++
                    unique ((,True) . normalise <$> cppInputs)
                  configFiles =
                    [ topDir dflags </> "settings"
                    , topDir dflags </> "targets" </> "default.target"
                    ]
                      ++ maybeToList (ghcVersionFile dflags)
                      ++ toolFiles ++ packagePaths ++ unlitPaths
                      ++ [db </> "package.cache" | db <- packageDbs]
                      ++ concatMap candidates ("ghcversion.h" : "stdc-predef.h" : forcedIncludes)
                  identity = cwd : argv ++ map show env ++ includeRoots
              tracked <- stamps (map absolute configFiles)
              current <- globalPackageCacheStamp dflags
              case (tracked, current) of
                (Just flagsStamp, Just cacheStamp) -> do
                  cacheBytes <- case prior of
                    Just (DependencyInputs _ _ (PackageCache oldStamp oldBytes) _ _)
                      | oldStamp == cacheStamp -> pure oldBytes
                    _ -> case cacheStamp of
                      InactiveGlobalPackageCache -> pure Nothing
                      ActiveGlobalPackageCache path fileStamp -> packageCacheBytes path fileStamp
                  let globalCache = PackageCache cacheStamp cacheBytes
                  let cachedPlans = case prior of
                        Just (DependencyInputs oldIdentity oldFlags oldCache _ plans)
                          | oldIdentity == identity && oldFlags == flagsStamp
                          , samePackageCache oldCache globalCache -> plans
                        _ -> Map.empty
                  files <- mapM (readOne includeRoots cachedPlans) allInputs
                  pure $ do
                    results <- sequenceA files
                    let (observations, plans) = unzip results
                    pure (DependencyInputs identity flagsStamp globalCache
                            (Map.fromList observations) (Map.fromList plans))
                _ -> pure Nothing
            _ -> pure Nothing

    readOne includeRoots cachedPlans (file, isHeader) = do
      let fullPath = absolute file
          planKey = (fullPath, isHeader)
      fileStamp <- stamp fullPath
      plan <- case Map.lookup planKey cachedPlans of
        Just existing@(FilePlan oldStamp _)
          | fileStamp == oldStamp -> pure (Just existing)
        _ -> readPlan includeRoots fullPath fileStamp isHeader
      case plan of
        Nothing -> pure Nothing
        Just filePlan@(FilePlan _ pathPlan) -> do
          paths <- maybe (pure Nothing) stampsPrepared pathPlan
          pure (Just ((file, paths), (planKey, filePlan)))

    readPlan includeRoots fullPath fileStamp isHeader = case fileStamp of
      Just original@Present{} -> do
        contents <- tryIOError (BS.readFile fullPath)
        case contents of
          Right bytes -> do
            unsupported <- checkPragmas isHeader fullPath bytes
            after <- stamp fullPath
            if after /= Just original || unsupported
              then pure Nothing
              else do
                paths <- mapM (resolvePaths includeRoots fullPath) (scanIncludes bytes)
                let watched = if isHeader then (fullPath :) <$> paths else paths
                pure (Just (FilePlan fileStamp (unique <$> watched)))
          Left _ -> pure (Just (FilePlan fileStamp Nothing))
      _ -> pure (Just (FilePlan fileStamp Nothing))

    checkPragmas isHeader path bytes
      | not ("options" `BS.isInfixOf` BS.map toLower bytes && "{-#" `BS.isInfixOf` bytes) = pure False
      -- GHC reads options again after CPP or Unlit. Keep the raw check when
      -- either phase could expose options absent from the original header.
      | isHeader || any (`isSuffixOf` path) [".lhs", ".lhs-boot"] = pure (hasUnsupportedPragma bytes)
      | otherwise = do
          buf <- hGetStringBuffer path
          let (_, options) = getOptions (initParserOpts dflags) (initSourceErrorContext dflags)
                               (supportedLanguagePragmas dflags) buf path
              args = map unLoc options
              cpp = xopt LangExt.Cpp dflags || any (`elem` ["-cpp", "-XCPP"]) args
              unsupported = any unsupportedSourceOption args || (cpp && hasUnsupportedPragma bytes)
          either (const True) id <$> try @SourceError (evaluate unsupported)

    resolvePaths includeRoots fullPath directives = do
      let (quoted, angled) = partitionIncludes directives
      quoteRoots <- case quoted of
        [] -> pure []
        _ -> do
          canon <- canonicalizePath fullPath
          pure [takeDirectory fullPath, takeDirectory canon]
      pure $
        concatMap (candidatePaths (quoteRoots ++ includeRoots) Nothing) quoted ++
        concatMap (candidatePaths includeRoots Nothing) angled

-- | Keep argument and environment identity in addition to probing paths.
-- Work with the user's request cwd, not a separately redirected -working-dir.
safeRequest :: [String] -> DynFlags -> Bool
safeRequest args dflags =
  not (isJust (workingDirectory dflags))
    && not (any unsupportedFlag args)

unsupportedFlag :: String -> Bool
unsupportedFlag arg =
  any (`isPrefixOf` arg)
    ["-F", "-fplugin", "-plugin-package", "-pgm", "-optF", "-working-dir"]

compilerEnvironment :: [String]
compilerEnvironment =
  ["PATH", "LANG", "LC_ALL", "LC_CTYPE", "LC_MESSAGES", "CPATH", "C_INCLUDE_PATH",
   "CPLUS_INCLUDE_PATH", "OBJC_INCLUDE_PATH", "GCC_EXEC_PREFIX", "COMPILER_PATH",
   "SDKROOT", "GHC_ENVIRONMENT", "GHC_PACKAGE_PATH", "SOURCE_DATE_EPOCH"]

unlitInputs :: DynFlags -> [FilePath] -> IO (Maybe [FilePath])
unlitInputs dflags sources
  | any (\file -> any (`isSuffixOf` file) [".lhs", ".lhs-boot"]) sources =
      fmap pure <$> findExecutable (pgm_L dflags)
  | otherwise = pure (Just [])

-- | Probe GCC's default include roots, front end and specs. Unsupported
-- preprocessors and nonstandard configured tool arguments use a cold scan.
readCppConfig :: DynFlags -> IO (Maybe ([FilePath], [FilePath]))
readCppConfig dflags = do
  let (prog, flags) = pgm_P dflags
      opts = map showOpt flags
  mbPath <- findExecutable prog
  case mbPath of
    Just path
      | "-E" `elem` opts
      , all (`elem` ["-E", "-undef", "-traditional", "-traditional-cpp"]) opts -> do
          let run = readProcessWithExitCode path
          (status, _, logText) <- run (opts ++ ["-x", "c", "-v", "/dev/null"]) ""
          (ccStatus, cc1, _) <- run ["-print-prog-name=cc1"] ""
          (specStatus, specs, _) <- run ["-print-file-name=specs"] ""
          pure $ do
            guard (all (== ExitSuccess) [status, ccStatus, specStatus])
            dirs <- includeSearchPaths (lines logText)
            ccPath <- singleLine cc1
            specsPath <- singleLine specs
            guard (isAbsolute ccPath && (specsPath == "specs" || isAbsolute specsPath))
            let tools = path : ccPath : [specsPath | specsPath /= "specs"]
            pure (tools, dirs)
    _ -> pure Nothing
  where
    singleLine value = case lines value of
      [line] -> Just line
      _ -> Nothing

includeSearchPaths :: [String] -> Maybe [FilePath]
includeSearchPaths output =
  case dropWhile (/= "#include <...> search starts here:") output of
    [] -> Nothing
    _ : paths ->
      case break (== "End of search list.") paths of
        (rows, _ : _) -> traverse path rows
        _ -> Nothing
  where
    path row = do
      name <- stripPrefix " " row
      guard (isAbsolute name)
      pure name

cppArguments :: [String] -> [String]
cppArguments [] = []
cppArguments ("-optP" : value : rest) = value : cppArguments rest
cppArguments (arg : rest) =
  maybe id (:) (stripPrefix "-optP" arg) (cppArguments rest)

cppFlagIncludes :: [String] -> Maybe [FilePath]
cppFlagIncludes [] = Just []
cppFlagIncludes ("-include" : path : rest) =
  (path :) <$> cppFlagIncludes rest
cppFlagIncludes (arg : rest)
  | any (`isPrefixOf` arg) ["-D", "-U"], length arg > 2 = cppFlagIncludes rest
  | otherwise = Nothing

-- | Detect directives whose dependencies cannot be proved from literal
-- include names. This is deliberately conservative about alternate spellings
-- of directives or per-module tool overrides.
scanIncludes :: BS.ByteString -> Maybe [Include]
scanIncludes bytes
  | any (`BS.isInfixOf` bytes) unsafeSyntax || BS.elem '\r' bytes = Nothing
  | otherwise = catMaybes <$> traverse readDirective (BS.lines (joinCppLines bytes))
  where
    unsafeSyntax =
      ["__has_include", "__has_embed", "__DATE__", "__TIME__", "__TIMESTAMP__",
       "??/", "??=", "%:"]

hasUnsupportedPragma :: BS.ByteString -> Bool
hasUnsupportedPragma bytes =
  case BS.breakSubstring "{-#" bytes of
    (_, rest)
      | BS.null rest -> False
      | otherwise ->
          let content = BS.drop 3 rest
              (pragma, _) = BS.breakSubstring "#-}" content
          in unsupportedOptions pragma || hasUnsupportedPragma content
  where
    unsupportedOptions pragma =
      case BS.words pragma of
        directive : _
          | BS.map toLower directive `elem` ["options", "options_ghc"] ->
              any (unsupportedSourceOption . BS.unpack . BS.dropWhile (`elem` ['\'', '"'])) (BS.words pragma)
        _ -> False

unsupportedSourceOption :: String -> Bool
unsupportedSourceOption option = unsupportedFlag option || any (`isPrefixOf` option) ["-optP", "-I"]

joinCppLines :: BS.ByteString -> BS.ByteString
joinCppLines = BS.concat . go
  where
    go bytes = case BS.breakSubstring "\\\n" bytes of
      (before, rest)
        | BS.null rest -> [before]
        | otherwise -> before : go (BS.drop 2 rest)

data Include = Quoted FilePath | Angled FilePath

readDirective :: BS.ByteString -> Maybe (Maybe Include)
readDirective line =
  case BS.uncons (BS.dropWhile horizontalSpace line) of
    Just ('#', rest) ->
      let (op, content) = BS.span (\c -> not (horizontalSpace c) && c /= '"' && c /= '<')
                          (BS.dropWhile horizontalSpace rest)
      in case op of
           "include" -> Just <$> readInclude content
           "include_next" -> Nothing
           "import" -> Nothing
           "embed" -> Nothing
           _ | BS.isInfixOf "/*" op -> Nothing
             | otherwise -> Just Nothing
    _ -> Just Nothing

readInclude :: BS.ByteString -> Maybe Include
readInclude value = do
  (delimiter, rest) <- BS.uncons (BS.dropWhile horizontalSpace value)
  let ending = if delimiter == '"' then '"' else '>'
      (name, end) = BS.break (== ending) rest
  guard (delimiter == '"' || delimiter == '<')
  guard (not (BS.null name) && not (BS.null end) && BS.all validCharacter name)
  pure ((if delimiter == '"' then Quoted else Angled) (BS.unpack name))
  where
    validCharacter c = c >= '!' && c <= '~' && c /= '\\'

horizontalSpace :: Char -> Bool
horizontalSpace c = c == ' ' || c == '\t' || c == '\r' || c == '\v' || c == '\f'

partitionIncludes :: [Include] -> ([FilePath], [FilePath])
partitionIncludes = foldr step ([], [])
  where
    step (Quoted path) (quoted, angled) = (path : quoted, angled)
    step (Angled path) (quoted, angled) = (quoted, path : angled)

candidatePaths :: [FilePath] -> Maybe FilePath -> FilePath -> [FilePath]
candidatePaths roots local path
  | isAbsolute path = [path]
  | otherwise = map (</> path) (maybe roots (: roots) local)

stamps :: [FilePath] -> IO (Maybe [(FilePath, FileStamp)])
stamps = stampsPrepared . unique

-- | Inspect each path in a deduplicated, ascending watch list.
stampsPrepared :: [FilePath] -> IO (Maybe [(FilePath, FileStamp)])
stampsPrepared = fmap sequenceA . traverse (\path -> fmap (path,) <$> stamp path)

stamp :: FilePath -> IO (Maybe FileStamp)
stamp path = do
  result <- tryIOError (getFileStatus path)
  pure $ case result of
    Left err | isDoesNotExistError err -> Just Missing
    Left _ -> Nothing
    Right st -> regularFileStamp st

-- | Record the identity and timestamps of a regular file.
regularFileStamp :: FileStatus -> Maybe FileStamp
regularFileStamp st
  | isRegularFile st =
      Just $ Present (statusChangeTimeHiRes st) (deviceID st) (fileID st) (fileSize st) (modificationTimeHiRes st)
  | otherwise = Nothing

unique :: Ord a => [a] -> [a]
unique = Set.toList . Set.fromList

#endif
