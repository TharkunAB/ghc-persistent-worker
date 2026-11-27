{-# LANGUAGE CPP #-}

-- | Reuse GHC's dependency analysis and Makefile rows between compatible requests.
module CliWorker.DependencyScan (
  DependencyScanner,
  newDependencyScanner,
  scanDependencies,
) where

import GHC.Utils.Logger (Logger)

#if MIN_VERSION_ghc(10,1,0) && !MIN_VERSION_ghc(10,2,0)
import CliWorker.DependencyInputs (DependencyInputs, changedDependencyInputs, discoveredInputsPredateScan, globalPackageCacheStamp, matchesGlobalPackageCacheStamp, refreshDependencyInputs, sameGlobalDependencyInputs)
import CliWorker.MappedAbi (mappedAbiFingerprint)
import Control.Exception (bracket, finally)
import Control.Monad (guard, unless, when)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Maybe (MaybeT (..))
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BS8
import Data.ByteString.Internal (fromForeignPtr)
import Data.Char (isAscii, isDigit, isHexDigit, isSpace, toLower)
import Data.List (find, isPrefixOf, isSuffixOf)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Time.Clock.POSIX (getPOSIXTime)
import GHC qualified
import GHC.Data.EnumSet qualified as EnumSet
import GHC.Data.FastString (mkFastString, unpackFS)
import GHC.Data.Graph.Directed (SCC (..))
import GHC.Data.Maybe (MaybeErr (..))
import GHC.Data.StringBuffer (StringBuffer (..), hGetStringBuffer, lexemeToString)
import GHC.Driver.Config.Logger (initLogFlags)
import GHC.Driver.Config.Parser (initParserOpts)
#ifdef GHC_WORKER_MKDEPEND_OUTPUT
import GHC.Driver.DynFlags (MkDependOutput (..))
#endif
import GHC.Driver.Env (HscEnv (..), hsc_known_home_modules, hsc_mod_graph, setModuleGraph)
import GHC.Driver.Flags (GeneralFlag (Opt_KeepTmpFiles))
import GHC.Driver.MakeFile (doMkDependModuleGraph)
import GHC.Driver.Monad (Session (Session), reflectGhc)
import GHC.Driver.Plugins (Plugins (..))
import GHC.Driver.Session (DynFlags (..), GhcMode (MkDepend), gopt, xopt)
import GHC.LanguageExtensions.Type qualified as LangExt
import GHC.Parser qualified as Parser
import GHC.Parser.Lexer (P (unP), PState (srcfiles), ParseResult (..), ParserOpts (..), initParserState)
import GHC.Types.Error (MessageClass (MCDiagnostic, MCInfo), Severity (..), isEmptyMessages)
import GHC.Types.SourceFile (HscSource (HsigFile))
import GHC.Types.SrcLoc (mkRealSrcLoc, noLoc, noSrcSpan, srcSpanFileName_maybe, unLoc)
import GHC.Unit.Env (preloadUnitsInfo, ue_homeUnitState)
import GHC.Unit.Info (collectIncludeDirs, unitExposedModules, unitHiddenModules, unitImportDirs)
import GHC.Unit.Module.Graph (
  ModuleGraphNode (..),
  ModuleNodeEdge (edgeTargetKey),
  ModuleNodeInfo (..),
  NodeKey,
  mapMG,
  mkModuleGraph,
  mkNodeKey,
 )
import GHC.Unit.Module.ModSummary (msHiFilePath, msHsFileOsPath, msHsFilePath, msObjFileOsPath, msObjFilePath)
import GHC.Unit.State (listUnitInfo)
import GHC.Utils.Error (DiagOpts (..))
import GHC.Utils.Fingerprint (Fingerprint, fingerprint0, fingerprintByteString, fingerprintString)
import GHC.Utils.Logger (initLogger, logFlags, pushLogHook, putLogMsg, setLogFlags)
import GHC.Utils.Misc (Direction (Forwards), escapeSpaces, reslash)
import GHC.Utils.Outputable (text)
import GHC.Utils.TmpFs (TempDir (..), cleanTempDirs, cleanTempFiles, initTmpFs, withSystemTempDirectory)
import System.Directory (copyFile, doesFileExist, getCurrentDirectory, removeFile, renameFile)
import System.Environment (lookupEnv)
import System.IO (IOMode (ReadMode), hClose, openBinaryTempFile, openBinaryTempFileWithDefaultPermissions, withBinaryFile)
import System.IO.Error (isDoesNotExistError, tryIOError)
import System.OsPath (OsPath)
import System.Posix.Files (getSymbolicLinkStatus, isRegularFile)
import System.FilePath (isAbsolute, makeRelative, normalise, splitExtension, takeDirectory, (<.>), (</>))

-- | Prepared scans in order of use. See Note [Retaining a large dependency graph].
data DependencyScanner = DependencyScanner (Maybe FilePath) (IORef [Prepared]) (IORef (Maybe (Maybe Fingerprint)))

data Prepared = Prepared
  { preparedArgs :: [String]
  , preparedEnv :: HscEnv
  , preparedSources :: [FilePath]
  , preparedDiscovered :: [FilePath]
  , preparedInputs :: DependencyInputs
  , preparedRows :: Map.Map NodeKey CachedRows
  , preparedWarningSources :: Set.Set FilePath
  , preparedMarkerExistence :: Map.Map FilePath Bool
  }

data CachedRows = CachedRows
  { rowHash :: Fingerprint
  , rowLocation :: (OsPath, OsPath)
  , rowStart :: BS.ByteString
  , rowEdges :: [(NodeKey, Maybe FilePath)]
  , rowHeaders :: [FilePath]
  , rowMarkerPaths :: Set.Set FilePath
  , rowBytes :: [BS.ByteString]
  }

-- | Construct an empty scanner. The caller serializes access and sets cwd and environment.
newDependencyScanner :: Maybe FilePath -> IO DependencyScanner
newDependencyScanner libdir = DependencyScanner libdir <$> newIORef [] <*> newIORef Nothing

-- | Scan one expanded @-M@ argument vector. A miss delegates to a regular GHC process.
scanDependencies :: DependencyScanner -> Logger -> [String] -> IO (Maybe String)
scanDependencies (DependencyScanner libdir state abiHash) logger args@("-M" : options) = runMaybeT do
  guard (not (any ("-ddump" `isPrefixOf`) options))
  guard ("-fdiagnostics-as-json" `notElem` options)
  previous <- liftIO (readIORef state)
  let matches p = preparedArgs p == args
      candidate = find matches previous
      otherScans = filter (not . matches) previous
  env <- liftIO $ maybe (GHC.runGhc libdir GHC.getSession) (pure . preparedEnv) candidate
  tmpfs <- liftIO initTmpFs
  diagnostics <- liftIO (newIORef [])
  let recordDiagnostic forward flags msgClass sourceSpan doc = case msgClass of
        MCDiagnostic SevIgnore _ _ -> pure ()
        MCDiagnostic severity _ _ -> do
          let owner = case severity of
                SevWarning -> unpackFS <$> srcSpanFileName_maybe sourceSpan
                _ -> Nothing
              action = forward flags msgClass sourceSpan doc
          atomicModifyIORef' diagnostics (\entries -> ((owner, action) : entries, ()))
        _ -> forward flags msgClass sourceSpan doc
      scanLogger = pushLogHook recordDiagnostic $
        setLogFlags logger (initLogFlags (hsc_dflags env))
  sess <- liftIO (Session <$> newIORef env{hsc_logger = scanLogger, hsc_tmpfs = tmpfs})
  -- A failed attempt discards only the state for its own arguments.
  liftIO (writeIORef state $! otherScans)
  result <- MaybeT $ reflectGhc (runMaybeT (scan diagnostics candidate)) sess
    `finally` (cleanTempFiles logger tmpfs >> cleanTempDirs logger tmpfs)
  liftIO $ writeIORef state $! retainScans (fst result) otherScans
  pure (snd result)
  where
    require reason value = MaybeT $ liftIO do
      when (case value of { Nothing -> True; Just _ -> False }) do
        traceDeps <- lookupEnv "GHC_WORKER_TRACE_DEPS"
        when (traceDeps == Just "1") $
          putLogMsg logger (logFlags logger) MCInfo noSrcSpan (text ("ghc-worker-deps: " ++ reason))
      pure value

    check reason ok = require reason (() <$ guard ok)

    scan diagnostics candidate = do
      (settings, sources, initialPackageStamp) <- case candidate of
        Just p -> pure (hsc_dflags (preparedEnv p), preparedSources p, Nothing)
        Nothing -> do
          flags <- lift GHC.getSessionDynFlags
          (parsed, leftovers, warnings) <-
            lift (GHC.parseDynamicFlags logger flags{ghcMode = MkDepend} (map noLoc options))
          let (targetFlags, sourceArgs, objects) = GHC.parseTargetFiles parsed (map unLoc leftovers)
              settings =
                targetFlags
                  { targetWays_ = Set.empty
                  , objectSuf_ = "o"
                  , hiSuf_ = "hi"
                  , depSuffixes = if null (depSuffixes targetFlags) then [""] else depSuffixes targetFlags
                  }
          check "bypass: CLI options or flag warnings" (isEmptyMessages warnings && null objects && verbosity settings <= 1)
          guard (not (gopt Opt_KeepTmpFiles settings))
          guard (all ((== Nothing) . snd) sourceArgs)
          let sources = map fst sourceArgs
          packageStamp <- liftIO (globalPackageCacheStamp settings)
          lift (GHC.setSessionDynFlags settings)
          context <- lift GHC.getSession
          check "bypass: package interfaces depend on filesystem search"
            (all fixedImportLocation (listUnitInfo (ue_homeUnitState (hsc_unit_env context))))
          targets <- lift (traverse (\s -> GHC.guessTarget s Nothing Nothing) sources)
          lift (GHC.setTargets targets)
          pure (settings, sources, Just packageStamp)

      makefile <- require "bypass: unsupported dependency output" (dependencyMakefile settings)
      context <- lift GHC.getSession
      root <- liftIO getCurrentDirectory
      packageIncludes <- case preloadUnitsInfo (hsc_unit_env context) of
        Failed _ -> require "bypass: package includes unavailable" Nothing
        Succeeded units -> pure (collectIncludeDirs units)
      let oldRows = maybe Map.empty preparedRows candidate
          oldHeaders = concatMap rowHeaders (Map.elems oldRows)
          oldMarkers = maybe Map.empty preparedMarkerExistence candidate
          previousSources = maybe sources preparedDiscovered candidate
          inputs prior discovered headers = refreshDependencyInputs prior root args settings discovered packageIncludes headers

      before <- liftIO (inputs (preparedInputs <$> candidate) previousSources oldHeaders) >>= require "bypass: initial input snapshot unavailable"
      check "bypass: global package cache changed while loading package state"
        (maybe True (`matchesGlobalPackageCacheStamp` before) initialPackageStamp)
      beforeMarkers <- liftIO (markerExistence (Map.keysSet oldMarkers))
      started <- liftIO getPOSIXTime
      changed <- case candidate of
        Nothing -> pure Set.empty
        Just p -> require "bypass: compiler or package inputs changed" (changedDependencyInputs (preparedInputs p) before)
      let reusable = case candidate of
            Nothing -> False
            Just _ -> True
          changedMarkers = Map.keysSet (Map.differenceWith sameExistence beforeMarkers oldMarkers)
          affected ms = any ((`Set.member` changed) . normalise)
            (msHsFilePath ms : maybe [] rowHeaders prior)
            || maybe False (not . Set.disjoint changedMarkers . rowMarkerPaths) prior
            where prior = Map.lookup (summaryKey ms) oldRows
          warningSources = maybe Set.empty preparedWarningSources candidate
          invalidate ms
            | affected ms || sourceKey root (msHsFilePath ms) `Set.member` warningSources = ms{GHC.ms_hs_hash = fingerprint0}
            | otherwise = ms
      lift (GHC.setSession (setModuleGraph (hsc_known_home_modules context)
        (mapMG invalidate (hsc_mod_graph context)) context))
      graph <- lift (GHC.depanal (depExcludeMods settings) True)
      sorted <- require "bypass: dependency cycle or instantiation" (traverse acyclic (GHC.topSortModuleGraph False graph Nothing))
      let nodes = [ (node, summary) | node@(ModuleNode _ (ModuleNodeCompile summary)) <- sorted ]
      nodeStarts <- MaybeT $ pure $ traverse (\(node, ms) -> do
        let key = mkNodeKey node
        start <- case Map.lookup key oldRows of
          -- The input check above covers the working directory. A prepared
          -- scan uses the same flags, including the dependency suffixes.
          Just prior | rowLocation prior == sourceRowLocation ms -> pure (rowStart prior)
          _ -> let start = firstRow root settings ms
               in BS8.pack start <$ guard (all isAscii start)
        pure (key, start)) nodes
      guard (Set.size (Set.fromList (map snd nodeStarts)) == length nodeStarts)
      let starts = Map.fromList nodeStarts
          locations = Map.fromList [(mkNodeKey node, msHiFilePath ms) | (node, ms) <- nodes]
          dependencies node = [(edgeTargetKey edge, Map.lookup (edgeTargetKey edge) locations) | edge <- edges node]
          matches node ms rows =
            rowHash rows == GHC.ms_hs_hash ms
              && Just (rowStart rows) == Map.lookup (mkNodeKey node) starts
              && rowEdges rows == dependencies node
          reuse node ms = do
            guard (reusable && not (affected ms))
            prior <- Map.lookup (mkNodeKey node) oldRows
            prior <$ guard (matches node ms prior)
          -- Rendering and assembly must use the same row reuse decision.
          plannedRows = [(node, ms, reuse node ms) | (node, ms) <- nodes]
          dirty = [(node, ms) | (node, ms, Nothing) <- plannedRows]
          render prepare flags requested = do
            let fragment = mkModuleGraph (map (prepare . fst) requested)
                order = [ (mkNodeKey node, start)
                        | AcyclicSCC node <- GHC.topSortModuleGraph False fragment Nothing
                        , Just start <- [Map.lookup (mkNodeKey node) starts] ]
            guard (length order == length requested)
            if null requested then pure Map.empty else lift (renderRows flags fragment order)
      analysisDiagnostics <- liftIO (readIORef diagnostics)
      owners <- require "bypass: unsupported diagnostic" (traverse fst analysisDiagnostics)
      let warningOwners = Set.fromList (map (sourceKey root) owners)
          graphSources = Set.fromList [sourceKey root (msHsFilePath ms) | (_, ms) <- nodes]
      check "bypass: diagnostic outside known source files" (warningOwners `Set.isSubsetOf` graphSources)
      liftIO (writeIORef diagnostics [])
      markerInfo <- liftIO (collectMarkerPaths settings dirty) >>= require "bypass: line markers unavailable"
      let markerPaths = Map.map snd markerInfo
      newMarkers <- liftIO (markerExistence (Set.unions (Map.elems markerPaths)))
      cache <- liftIO $ if depIncludeCppDeps settings && not (null dirty)
        then openCppCache abiHash root libdir args
        else pure Nothing
      let keys = case cache of
            Just (_, salt, _) -> Map.fromList
              [(mkNodeKey node, key) | (node, ms) <- dirty
              , sourceKey root (msHsFilePath ms) `Set.notMember` warningOwners
              , Just (True, _) <- [Map.lookup (mkNodeKey node) markerInfo]
              , Just key <- [emptyCppKey context salt ms]]
            Nothing -> Map.empty
          hits = case cache of
            Just (_, _, entries) -> Map.filter (`Set.member` entries) keys
            Nothing -> Map.empty
          cachedNodes = filter ((`Map.member` hits) . mkNodeKey . fst) dirty
          freshNodes = filter ((`Map.notMember` hits) . mkNodeKey . fst) dirty
      cachedRows <- render withoutCppDeps settings{depIncludeCppDeps = False} cachedNodes
      freshRows <- render id settings freshNodes
      let newRows = Map.union cachedRows freshRows
      check "bypass: diagnostic from Makefile emitter" =<< liftIO (null <$> readIORef diagnostics)
      headers <- lift (collectHeaders settings freshRows freshNodes)
      let newHeaders = Map.union (Map.fromList headers) (Map.map (const []) hits)
          certified = Set.fromList
            [ key | (node, []) <- headers, Just key <- [Map.lookup node keys] ]
      rows <- MaybeT $ pure $ traverse (\(node, ms, planned) -> do
        let key = mkNodeKey node
        cached <- case planned of
          Just prior -> Just prior
          Nothing -> CachedRows (GHC.ms_hs_hash ms) (sourceRowLocation ms) <$> Map.lookup key starts
                       <*> pure (dependencies node) <*> Map.lookup key newHeaders
                       <*> Map.lookup key markerPaths <*> Map.lookup key newRows
        pure (key, cached)) plannedRows
      afterOld <- liftIO (inputs (Just before) previousSources oldHeaders) >>= require "bypass: input snapshot unavailable after scan"
      check "bypass: inputs changed during scan" (afterOld == before)
      let discovered = Set.toList (Set.fromList (sources ++ map (msHsFilePath . snd) nodes))
          currentHeaders = concatMap (rowHeaders . snd) rows
      -- The post-scan snapshot already covers all inputs when the graph keeps
      -- the same sources and headers. New inputs need their own snapshot.
      after <- if previousSources == discovered && Set.fromList oldHeaders == Set.fromList currentHeaders
        then pure afterOld
        else do
          final <- liftIO (inputs (Just afterOld) discovered currentHeaders) >>= require "bypass: final input snapshot unavailable"
          check "bypass: global inputs changed in final snapshot" (sameGlobalDependencyInputs afterOld final)
          pure final
      check "bypass: newly discovered input changed near scan" (discoveredInputsPredateScan started before after)
      afterMarkers <- liftIO (markerExistence (Map.keysSet beforeMarkers `Set.union` Map.keysSet newMarkers))
      check "bypass: line marker existence changed during scan" $
        beforeMarkers `Map.isSubmapOf` afterMarkers && newMarkers `Map.isSubmapOf` afterMarkers
      let currentMarkers = Map.restrictKeys afterMarkers (Set.unions (map (rowMarkerPaths . snd) rows))
      scanEnv <- lift GHC.getSession
      neutralLogger <- liftIO initLogger
      liftIO $ do
        installRows makefile (concatMap (rowBytes . snd) rows)
        mapM_ snd (reverse analysisDiagnostics)
        case cache of
          Just (path, _, entries) | not (certified `Set.isSubsetOf` entries) ->
            writeCppCache path (certified `Set.union` Set.fromList (Map.elems hits)) entries
          _ -> pure ()
      let summary = case (reusable, length dirty) of
            (True, 0) -> "hit " ++ show (length nodes)
            (True, n) -> "partial " ++ show n ++ "/" ++ show (length nodes)
            _ -> "full " ++ show (length nodes)
      pure (Prepared args scanEnv{hsc_logger = neutralLogger} sources discovered after (Map.fromList rows) warningOwners currentMarkers, summary ++ case cache of
        Just {} -> " cpp-cache " ++ show (Map.size hits) ++ "/" ++ show (Map.size keys)
        Nothing -> "")

    -- MkDepend can read the CPP dependency flag from each module summary.
    withoutCppDeps (ModuleNode deps (ModuleNodeCompile summary)) =
      let flags = (GHC.ms_hspp_opts summary){depIncludeCppDeps = False}
       in ModuleNode deps (ModuleNodeCompile summary{GHC.ms_hspp_opts = flags})
    withoutCppDeps node = node

    -- MkDepend fixes the interface path for packages with one import directory.
    -- For multiple directories GHC selects the first existing interface. A
    -- file move can change that path without changing the package database.
    fixedImportLocation unit = case unitImportDirs unit of
      [_] -> True
      _ -> null (unitExposedModules unit) && null (unitHiddenModules unit)

    sameExistence new old
      | new == old = Nothing
      | otherwise = Just new

    summaryKey ms = mkNodeKey (ModuleNode [] (ModuleNodeCompile ms))

    acyclic (AcyclicSCC InstantiationNode{}) = Nothing
    acyclic (AcyclicSCC n) = Just n
    acyclic (CyclicSCC _) = Nothing

    edges (ModuleNode deps _) = deps
    edges _ = []

    lift = MaybeT . fmap Just

scanDependencies _ _ _ = pure Nothing

-- | Keep the two most recent scans and at most one larger graph.
retainScans :: Prepared -> [Prepared] -> [Prepared]
retainScans newest [] = [newest]
retainScans newest (recent : older)
  | first : rest <- older
  , let largest = foldl' larger first rest
  , size largest > size newest + size recent = [newest, recent, largest]
  | otherwise = [newest, recent]
  where
    size = Map.size . preparedRows
    larger a b = if size a >= size b then a else b

{- Note [Retaining a large dependency graph]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Hadrian can scan several small packages after it scans the compiler. Keeping
only the last two packages makes the next compiler edit rebuild its graph.
Keep the two most recent scans. Keep an older graph only when it has more
modules than both recent graphs combined. This bounds the number of retained
compiler environments at three and leaves two slots for alternating packages.
-}

{- Note [Dependency scan diagnostics]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
GHC emits warnings while it constructs source summaries. Reusing a summary
would omit its warnings. Record the owning source files, and invalidate their
summaries on the next request. Buffer warnings until the scan succeeds, then
emit them in the order GHC reported them. Delegate diagnostics without a known
source file to the real driver.

GHC emits the rows for a fragment in its own topological order. This order
can differ from the order for the full graph. Delegate any diagnostics from
fragment emission so the driver reports them in the regular order. The extra
parse here only finds CPP inputs. It must not emit a second set of warnings.
-}

sourceKey :: FilePath -> FilePath -> FilePath
sourceKey root path = normalise (root </> path)

-- | Observe the same existence predicate as the stock parser. A LINE path
-- can name a missing file. If the file appears, GHC adds a prerequisite.
markerExistence :: Set.Set FilePath -> IO (Map.Map FilePath Bool)
markerExistence paths =
  Map.fromAscList <$> traverse (\path -> (path,) <$> doesFileExist path) (Set.toAscList paths)

-- | Collect LINE paths before GHC filters them by existence. The Boolean
-- records a marker-free buffer so the disk cache can reuse the same check.
-- Inspect the preprocessed input because CPP and Unlit can generate markers.
collectMarkerPaths ::
  DynFlags -> [(ModuleGraphNode, GHC.ModSummary)] -> IO (Maybe (Map.Map NodeKey (Bool, Set.Set FilePath)))
collectMarkerPaths settings dirty = runMaybeT $ Map.fromList <$> traverse collect dirty
  where
    collect (node, summary)
      | not (depIncludeCppDeps settings) = pure (mkNodeKey node, (False, Set.empty))
      | otherwise = do
          let flags = GHC.ms_hspp_opts summary
              file = GHC.ms_hspp_file summary
              source = normalise <$> GHC.ml_hs_file (GHC.ms_location summary)
              TempDir tmp = tmpDir flags
              selector
                | GHC.ms_hsc_src summary == HsigFile = Parser.parseSignature
                | otherwise = Parser.parseModule
          buffer <- MaybeT $ either (const Nothing) Just <$> tryIOError
            (maybe (hGetStringBuffer file) pure (GHC.ms_hspp_buf summary))
          (markerFree, names) <- case simpleMarkerNames buffer of
            Just known -> pure (null known, known)
            Nothing -> do
              let location = mkRealSrcLoc (mkFastString file) 1 1
              MaybeT $ pure $ case unP selector (initParserState (initParserOpts flags) buffer location) of
                PFailed _ -> Nothing
                POk state _ -> Just (False, map unpackFS (srcfiles state))
          let paths = Set.fromList
                [ path
                | name <- names
                , not ("<" `isPrefixOf` name)
                , let path = normalise name
                , path /= normalise file
                , Just path /= source
                , not (tmp `isPrefixOf` path)
                ]
          pure (mkNodeKey node, (markerFree, paths))

-- | Return a superset of paths for plain GNU CPP markers. The full parser
-- handles Haskell LINE pragmas and every other beginning-of-line hash.
simpleMarkerNames :: StringBuffer -> Maybe [FilePath]
simpleMarkerNames buffer@StringBuffer{buf, cur, len}
  | not (BS.isValidUtf8 contents) = Nothing
  | pragma contents = Nothing
  | any (`BS.isInfixOf` contents) (map BS8.pack ["\r#", "\f#"]) = Nothing
  | otherwise = markers contents
  where
    contents = fromForeignPtr buf cur (len - cur)
    pragma bytes = case BS8.breakSubstring (BS8.pack "{-#") bytes of
      (_, rest) | BS8.null rest -> False
      (_, rest) ->
        let body = BS8.drop 3 rest
            start = len - BS.length body
            decoded = lexemeToString buffer{cur = start} (BS.length body)
            name = map toLower (take 6 (dropWhile isSpace decoded))
         in "line" `isPrefixOf` name || name == "column" || pragma body

    markers bytes = case BS8.uncons bytes of
      Just ('#', body) -> do
        let (line, rest) = BS8.break (== '\n') body
            next = BS8.drop 1 rest
        -- GHC's line_prag1 lexer requires a quoted filename on this
        -- line. The UTF-8 check above excludes non-canonical quotes.
        if not (BS8.elem '"' line)
          then markers next
          else do
            name <- gnuName line
            (name :) <$> markers next
      _ -> case BS8.breakSubstring (BS8.pack "\n#") bytes of
        (_, rest) | BS8.null rest -> Just []
        (_, rest) -> markers (BS8.drop 1 rest)

    gnuName line = do
      (' ', number) <- BS8.uncons line
      let (digits, filename) = BS8.span isDigit number
      guard (not (BS8.null digits))
      (' ', quoted) <- BS8.uncons filename
      ('"', body) <- BS8.uncons quoted
      let (name, suffix) = BS8.break (== '"') body
      guard (BS8.all (\c -> c >= ' ' && c <= '~' && c /= '\\') name)
      ('"', trailing) <- BS8.uncons suffix
      guard (BS8.null trailing || BS8.isPrefixOf (BS8.pack " ") trailing)
      guard (all (\flag -> BS8.length flag == 1 && BS8.head flag `elem` ['1' .. '4']) (BS8.words trailing))
      pure (BS8.unpack name)

{- Note [Durable empty CPP certificates]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
The Makefile emitter parses modules to collect extra source files. A
certificate records a successful parse with no diagnostics and no extra
source files. On a hit, GHC still discovers modules and resolves imports.
Turning off the CPP dependency step for that module emits the same rows.
Only ordinary marker-free and plugin-free modules can get certificates.
ParserOpts supplies the effective extension and built-in warning flags.
The stock parser has no category-based warning of its own. The same argv
and raw source supply the category flags. Plugins can change parser
diagnostics and are excluded.
Use a private cache directory. Persistent reuse requires a fingerprint of the
worker and its mapped libraries.
-}

-- | Load certificates for this worker, working directory and argument vector.
openCppCache ::
  IORef (Maybe (Maybe Fingerprint)) -> FilePath -> Maybe FilePath -> [String] ->
  IO (Maybe (FilePath, Fingerprint, Set.Set BS.ByteString))
openCppCache abiHash root libdir args = do
  configured <- lookupEnv "GHC_WORKER_CPP_CACHE"
  case configured of
    Just directory | isAbsolute directory -> do
      let path = directory </> "empty-cpp-v2.cache"
      result <- tryIOError do
        previous <- readIORef abiHash
        identity <- case previous of
          Just known -> pure known
          Nothing -> do
            digest <- mappedAbiFingerprint
            writeIORef abiHash (Just digest)
            pure digest
        case identity of
          Nothing -> pure Nothing
          Just known -> do
            entries <- readCppCache path
            pure $ (path, fingerprintString (show (known, root, libdir, args)),) <$> entries
      pure (either (const Nothing) id result)
    _ -> pure Nothing

-- | Treat an unrecognized or damaged file as a miss and leave it in place.
readCppCache :: FilePath -> IO (Maybe (Set.Set BS.ByteString))
readCppCache path = do
  status <- tryIOError (getSymbolicLinkStatus path)
  loaded <- case status of
    Right info | isRegularFile info ->
      tryIOError (withBinaryFile path ReadMode (`BS.hGet` (cppCacheLimit + 1)))
    _ -> pure (BS.empty <$ status)
  pure $ case loaded of
    Left err | isDoesNotExistError err -> Just Set.empty
    Right bytes | BS.length bytes <= cppCacheLimit -> do
      (tag : checksum : rows) <- pure (BS8.lines bytes)
      guard (tag == cppCacheVersion && all valid rows)
      guard (checksum == cppCacheChecksum (BS8.unlines rows))
      pure (Set.fromList rows)
    _ -> Nothing
  where
    valid row = BS.length row == 32 && BS8.all isHexDigit row

cppCacheVersion :: BS.ByteString
cppCacheVersion = BS8.pack "ghc-worker-empty-cpp-v2"

cppCacheLimit :: Int
cppCacheLimit = 1024 * 1024

cppCacheChecksum :: BS.ByteString -> BS.ByteString
cppCacheChecksum = BS8.pack . show . fingerprintByteString

-- | Atomically replace the bounded certificate set.
writeCppCache :: FilePath -> Set.Set BS.ByteString -> Set.Set BS.ByteString -> IO ()
writeCppCache path certified previous = do
  let maxEntries = (cppCacheLimit - BS.length cppCacheVersion - 34) `div` 33
      newest = Set.take maxEntries certified
      older = Set.take (maxEntries - Set.size newest) (previous `Set.difference` newest)
      payload = BS8.unlines (Set.toAscList (newest `Set.union` older))
      bytes = BS8.unlines [cppCacheVersion, cppCacheChecksum payload] <> payload
  existing <- readCppCache path
  unless (existing == Nothing) do
    _ <- tryIOError $
      bracket
        (openBinaryTempFile (takeDirectory path) ".ghc-worker-cpp.tmp")
        (\(temp, handle) -> do
          _ <- tryIOError (hClose handle)
          _ <- tryIOError (removeFile temp)
          pure ())
        (\(temp, handle) -> BS.hPut handle bytes >> hClose handle >> renameFile temp path)
    pure ()

-- | Key an ordinary buffer already checked for markers by collectMarkerPaths.
emptyCppKey :: HscEnv -> Fingerprint -> GHC.ModSummary -> Maybe BS.ByteString
emptyCppKey context salt summary = do
  let flags = GHC.ms_hspp_opts summary
      path = msHsFilePath summary
      plugins = hsc_plugins context
      ParserOpts extensions diagnostic = initParserOpts flags
      warningFlagsKey = map fromEnum . EnumSet.toList
  guard (not (xopt LangExt.Cpp flags) && GHC.ms_hspp_file summary == path)
  guard (".hs" `isSuffixOf` path || ".hs-boot" `isSuffixOf` path)
  guard (null (pluginModNames flags) && null (externalPluginSpecs flags))
  guard (null (EnumSet.toList (dumpFlags flags)) && verbosity flags <= 1)
  guard (null (staticPlugins plugins) && null (externalPlugins plugins) && null (loadedPlugins plugins))
  case GHC.ms_parsed_mod summary of
    Just _ -> Nothing
    Nothing -> pure ()
  StringBuffer{buf, cur, len} <- GHC.ms_hspp_buf summary
  let bytes = fromForeignPtr buf cur (len - cur)
  pure $ BS8.pack $ show $ fingerprintString $ show
    ( salt, path, GHC.ms_hs_hash summary, fingerprintByteString bytes, extensions
    , warningFlagsKey (diag_warning_flags diagnostic)
    , warningFlagsKey (diag_fatal_warning_flags diagnostic)
    , diag_warn_is_error diagnostic
    , diag_reverse_errors diagnostic
    , diag_max_errors diagnostic
    )

-- | Get CPP inputs, using rendered rows when they have an unambiguous format.
collectHeaders ::
  DynFlags ->
  Map.Map NodeKey [BS.ByteString] ->
  [(ModuleGraphNode, GHC.ModSummary)] ->
  GHC.Ghc [(NodeKey, [FilePath])]
collectHeaders settings rendered dirty = do
  context <- GHC.getSession
  liftIO $ do
    let quiet _ _ _ _ _ = pure ()
        logger = pushLogHook quiet (hsc_logger context)
    sess <- Session <$> newIORef context{hsc_logger = logger}
    flip reflectGhc sess $ traverse (\(node, ms) -> do
      let key = mkNodeKey node
      deps <- case Map.lookup key rendered >>= renderedHeaders settings ms of
        Just paths -> pure paths
        Nothing
          | depIncludeCppDeps settings || xopt LangExt.Cpp (GHC.ms_hspp_opts ms) ->
              GHC.pm_extra_src_files <$> GHC.parseModule ms
          | otherwise -> pure []
      pure (key, deps)) dirty

{- Note [CPP inputs in dependency rows]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
In GHC.Driver.MakeFile.processDeps, the first row for a module lists all its
object targets against the source file. With -include-cpp-deps, each CPP
input has the same combined targets. Import and boot prerequisites list one
object target per row. With distinct ways, we can distinguish CPP inputs by
matching the first row's target list. These are paths for the same files:
the emitter normalises them and makes them relative to the working directory
where possible.

For one way, we cannot distinguish the two kinds of row. Use GHC.parseModule
for that case, for literate inputs, and for paths that require decoding or
unescaping. When -include-cpp-deps is off, the rows do not contain the CPP
inputs, so use the existing parser path for CPP modules.
-}

-- | Recover simple CPP prerequisites from GHC's multi-way output.
renderedHeaders :: DynFlags -> GHC.ModSummary -> [BS.ByteString] -> Maybe [FilePath]
renderedHeaders settings ms (source : rest) = do
  guard (depIncludeCppDeps settings)
  guard (Set.size (Set.fromList (depSuffixes settings)) >= 2)
  guard (not (any (`isSuffixOf` msHsFilePath ms) [".lhs", ".lhs-boot"]))
  let delimiter = BS8.pack " : "
      (targets, sourceDependency) = BS.breakSubstring delimiter source
      prefix = targets <> delimiter
      headers = [path | row <- rest, Just path <- [BS.stripPrefix prefix row]]
  guard (not (BS.null sourceDependency) && not (BS8.elem '\\' targets))
  traverse simplePath headers
  where
    simplePath raw = BS8.unpack raw <$ guard (not (BS.null raw) && BS8.all plain raw)
    plain c = isAscii c && not (isSpace c) && c /= '\\'
renderedHeaders _ _ [] = Nothing

-- | The paths that determine the initial Makefile row.
sourceRowLocation :: GHC.ModSummary -> (OsPath, OsPath)
sourceRowLocation ms = (msHsFileOsPath ms, msObjFileOsPath ms)

-- | Match the initial source row emitted by GHC for this module.
firstRow :: FilePath -> DynFlags -> GHC.ModSummary -> String
firstRow root settings ms =
  unwords (map prepare objects) ++ " : " ++ prepare (makeRelative root (msHsFilePath ms))
  where
    prepare = escapeSpaces . reslash Forwards . normalise
    (base, extension) = splitExtension (msObjFilePath ms)
    objects = [base <.> (suffix ++ drop 1 extension) | suffix <- depSuffixes settings]

-- | Only file-based Makefile output can use the worker's row cache.
dependencyMakefile :: DynFlags -> Maybe FilePath
#ifdef GHC_WORKER_MKDEPEND_OUTPUT
dependencyMakefile settings = case (depMakefile settings, depJson settings) of
  (MkDepend_Default path, MkDepend_None) -> Just path
  (MkDepend_Explicit path, MkDepend_None) -> Just path
  _ -> Nothing
#else
dependencyMakefile = Just . depMakefile
#endif

-- | Render worker fragments to a private file with the selected GHC API.
setDependencyMakefile :: FilePath -> DynFlags -> DynFlags
#ifdef GHC_WORKER_MKDEPEND_OUTPUT
setDependencyMakefile path settings = settings{depMakefile = MkDepend_Explicit path}
#else
setDependencyMakefile path settings = settings{depMakefile = path}
#endif

-- | Let GHC render only the requested modules into a private Makefile.
renderRows ::
  DynFlags -> GHC.ModuleGraph -> [(NodeKey, BS.ByteString)] ->
  GHC.Ghc (Map.Map NodeKey [BS.ByteString])
renderRows settings fragment owners = do
  context <- GHC.getSession
  liftIO $ withSystemTempDirectory "ghc-dependency-rows." $ \dir -> do
    let path = dir </> "fragment.mk"
    sess <- Session <$> newIORef context
    reflectGhc (doMkDependModuleGraph (setDependencyMakefile path settings) fragment) sess
    output <- BS8.lines <$> BS.readFile path
    case output of
      marker : rest | marker == startMarker
        , (body, [end]) <- break (== endMarker) rest
        , end == endMarker
        , Just rows <- splitRows owners body -> pure (Map.fromList rows)
      _ -> fail "Cannot partition GHC dependency rows"

-- | Split a fragment at the standard source row for each module in emitter order.
splitRows ::
  [(NodeKey, BS.ByteString)] -> [BS.ByteString] ->
  Maybe [(NodeKey, [BS.ByteString])]
splitRows [] [] = Just []
splitRows ((key, start) : owners) (line : rest)
  | line == start = do
      let (body, remaining) = case owners of
            [] -> (rest, [])
            (_, next) : _ -> break (== next) rest
      ((key, line : body) :) <$> splitRows owners remaining
splitRows _ _ = Nothing

startMarker, endMarker :: BS.ByteString
startMarker = BS8.pack "# DO NOT DELETE: Beginning of Haskell dependencies"
endMarker = BS8.pack "# DO NOT DELETE: End of Haskell dependencies"

-- | Replace the generated interval and retain the original Makefile as GHC's backup.
installRows :: FilePath -> [BS.ByteString] -> IO ()
installRows path rows = do
  exists <- doesFileExist path
  old <- if exists then BS.readFile path else pure BS.empty
  let (prefix, markerAndBody) = break (== startMarker) (BS8.lines old)
      onlyTail = BS8.unlines [endMarker]
      suffix = case markerAndBody of
        [] -> BS.empty
        _ : rest -> case break (== endMarker) rest of
          (_, []) -> BS.empty
          (_, _ : trailer) ->
            let trailerBytes = BS8.unlines trailer
            in if BS8.isSuffixOf (BS8.pack "\n") old || BS.null trailerBytes
                 then trailerBytes
                 else BS.init trailerBytes
      new = BS.concat [BS8.unlines (prefix ++ (startMarker : rows)), onlyTail, suffix]
  bracket
    (openBinaryTempFileWithDefaultPermissions (takeDirectory path) ".ghc-dependency.tmp")
    (\(staged, handle) -> do
      _ <- tryIOError (hClose handle)
      _ <- tryIOError (removeFile staged)
      pure ())
    \(staged, handle) -> do
      BS.hPut handle new
      hClose handle
      -- System.Directory.copyFile already stages its destination beside it,
      -- copies the source permissions and atomically renames the result.
      if exists then copyFile path (path ++ ".bak") else pure ()
      renameFile staged path

#else

-- | Placeholder for GHC releases without the supported dependency emitter API.
data DependencyScanner = DependencyScanner

-- | Construct a scanner that delegates to a regular GHC process.
newDependencyScanner :: Maybe FilePath -> IO DependencyScanner
newDependencyScanner _ = pure DependencyScanner

-- | Delegate dependency requests on unsupported compiler releases.
scanDependencies :: DependencyScanner -> Logger -> [String] -> IO (Maybe String)
scanDependencies _ _ _ = pure Nothing

#endif
