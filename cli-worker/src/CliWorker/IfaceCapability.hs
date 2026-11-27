{-# LANGUAGE CPP #-}

-- | Optional command-line queries about successful compiler outputs.
module CliWorker.IfaceCapability (ifaceCapabilityVersion, runIfaceCapability) where

#ifdef GHC_WORKER_IFACE_CAPABILITY

import CliWorker.Compiler (checkFlags)
import Control.Exception (SomeAsyncException, SomeException, displayException, fromException, throwIO, try)
import Control.Monad (forM_, unless)
import Control.Monad.IO.Class (liftIO)
import qualified Data.ByteString as BS
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.List (intercalate, isPrefixOf)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import GHC (getSession, mkGeneralLocated, moduleName, moduleNameString, runGhc, unLoc)
import GHC.Data.StringBuffer (stringBufferFromByteString)
import GHC.Driver.Backend (backendWritesFiles)
import GHC.Driver.Config.Parser (initParserOpts, supportedLanguagePragmas)
import GHC.Driver.DynFlags
import GHC.Driver.Env
import GHC.Driver.Session (parseDynamicFilePragma, parseDynamicFlagsCmdLine)
import GHC.Iface.Binary
import GHC.Iface.Ext.Fields
import GHC.Iface.Recomp.Types
import GHC.Parser.Header (getOptions)
import qualified GHC.LanguageExtensions.Type as Ext
import GHC.Types.Error
import GHC.Types.SourceError (initSourceErrorContext)
import GHC.Types.SourceFile (HscSource(HsSrcFile))
import GHC.Unit.Types (moduleUnit, moduleUnitId, unitString)
import GHC.Unit.Module.Deps
import GHC.Unit.Module.ModIface
import GHC.Utils.Fingerprint
import System.Directory (makeAbsolute)
import System.FilePath (normalise, takeExtension)
import System.IO (hPutStrLn, stderr)
#endif

-- | Version of the optional output protocol. Zero denotes an unavailable API.
ifaceCapabilityVersion :: Int
#ifdef GHC_WORKER_IFACE_CAPABILITY
ifaceCapabilityVersion = 2
#else
ifaceCapabilityVersion = 0
#endif

-- | Run a query. Report failure to establish a certificate as ineligibility.
runIfaceCapability :: [String] -> IO ()
#ifdef GHC_WORKER_IFACE_CAPABILITY
runIfaceCapability request = do
  result <- try @SomeException $ case request of
    ["fingerprint", "--evidence", libdir, staticHi, dynamicHi] ->
      runGhc (Just libdir) $ do
        hsc <- getSession
        liftIO (fingerprintPair hsc staticHi dynamicHi)
    "certify" : "--evidence" : libdir : src : staticHi : dynamicHi : "--" : raw ->
      runGhc (Just libdir) $ do
        hsc <- getSession
        liftIO (inspect hsc src staticHi dynamicHi raw)
    _ -> fail "invalid interface capability arguments"
  case result of
    Left err
      | Just async <- (fromException err :: Maybe SomeAsyncException) -> throwIO async
      | otherwise -> hPutStrLn stderr (displayException err) >> putStrLn "ineligible"
    Right rows -> mapM_ putStrLn rows
#else
runIfaceCapability _ = putStrLn "ineligible"
#endif

#ifdef GHC_WORKER_IFACE_CAPABILITY
fingerprintPair :: HscEnv -> FilePath -> FilePath -> IO [String]
fingerprintPair hsc staticHi dynamicHi = do
  require (takeExtension staticHi == ".hi" && takeExtension dynamicHi == ".dyn_hi")
    "invalid interface suffixes"
  let flags = hsc_dflags hsc
  (s, sh, _) <- readFor hsc flags staticHi
  (d, dh, _) <- readFor hsc (setDynamicNow flags) dynamicHi
  require (mi_module s == mi_module d && mi_iface_hash s == mi_iface_hash d)
    "mismatched static/dynamic pair"
  sfp <- normalize s
  dfp <- normalize d
  after <- mapM hashFile [staticHi, dynamicHi]
  require (after == [sh, dh]) "changing inputs"
  let normalized = unwords ["normalized-iface-v1", show sfp, show dfp]
      modl = mi_module s
  provider <- evidenceRow
    ["provider", unitString (moduleUnitId modl), unitString (moduleUnit modl),
     moduleNameString (moduleName modl), show (mi_mod_hash s), show (mi_mod_hash d)]
  pure [normalized, provider]
  where
    normalize iface =
      fingerprintNormalizedIface iface >>= maybe (fail "unsupported interface body") pure

eligible :: DynFlags -> Bool
eligible flags =
  checkFlags flags
    && backendWritesFiles (backend flags)
    && not (xopt Ext.QuasiQuotes flags)
    && not (any (flip gopt flags)
         [ Opt_ForceRecomp, Opt_ByteCode, Opt_ByteCodeAndObjectCode
         , Opt_WriteByteCode, Opt_WriteIfSimplifiedCore, Opt_WriteHie, Opt_Hpc
         ])

ordinary :: Usage -> Bool
ordinary UsagePackageModule{} = True
ordinary UsageHomeModule{} = True
ordinary _ = False

require :: Bool -> String -> IO ()
require ok reason = unless ok (fail reason)

inspect :: HscEnv -> FilePath -> FilePath -> FilePath -> [String] -> IO [String]
inspect hsc src staticHi dynamicHi raw = do
  require (takeExtension src == ".hs" && takeExtension staticHi == ".hi" &&
           takeExtension dynamicHi == ".dyn_hi") "source or interface way unsupported"
  require (length (filter (== "-c") raw) == 1) "expected one -c"
  let cliInput = map (\a -> if a == "-c" then "-no-link" else a) (removeHadrianRts raw)
  require (not (any (\a -> take 1 a == "@" || a `elem` ["+RTS","-RTS","--RTS"]) cliInput))
    "response or RTS options unsupported"
  let logger = hsc_logger hsc
      old = (hsc_dflags hsc) { ghcMode = OneShot, ghcLink = NoLink }
  (initial, unparsed, warnings) <- parseDynamicFlagsCmdLine logger old (map (mkGeneralLocated "capability") cliInput)
  require (map unLoc unparsed == [src] && isEmptyMessages warnings) "unparsed or warned command flags"
  require (eligible initial && packageEnv initial == Just "-"
           && "-no-user-package-db" `elem` cliInput && "-user-package-db" `notElem` cliInput) "unsafe command options or implicit package environment"
  require (not (any ("-pgm" `isPrefixOf`) cliInput)) "custom tool commands unsupported"
  sourceBytes <- BS.readFile src
  require (not (BS.pack [239,187,191] `BS.isPrefixOf` sourceBytes) && not (BS.elem 0 sourceBytes))
    "unsupported source encoding"
  let sourceBefore = fingerprintByteString sourceBytes
      (sourceWarnings, sourceArgs) = getOptions
        (initParserOpts (gopt_unset initial Opt_Haddock))
        (initSourceErrorContext initial) (supportedLanguagePragmas initial)
        (stringBufferFromByteString sourceBytes) src
  (effective, sourceLeftovers, driverWarnings) <- parseDynamicFilePragma logger initial sourceArgs
  require (null sourceLeftovers && not (any (isPrefixOf "-pgm" . unLoc) sourceArgs))
    "unsupported source options"
  require (isEmptyMessages sourceWarnings && isEmptyMessages driverWarnings && eligible effective &&
           gopt Opt_BuildDynamicToo effective) "unsafe source options or missing paired way"
  forM_ [(outputHi effective, staticHi), (dynOutputHi effective, dynamicHi)] $ \(explicit, supplied) ->
    forM_ explicit $ \path -> do
      normalPath <- normalise <$> makeAbsolute path
      normalSupplied <- normalise <$> makeAbsolute supplied
      require (normalPath == normalSupplied) "supplied interface differs from compiler output"
  let readConsumer flags path = do
        (iface,before,meta) <- readFor hsc flags path
        require (moduleUnitId (mi_module iface) == homeUnitId_ effective) "wrong consumer module unit"
        require (mi_sr_src_hash meta == sourceBefore) "source digest differs from successful interface"
        require (all ordinary (mi_sr_usages meta)) "interface records non-interface inputs"
        pure (iface,before,mi_sr_usages meta)
  (s, sh, su) <- readConsumer effective staticHi
  (d, dh, du) <- readConsumer (setDynamicNow effective) dynamicHi
  require (mi_module s == mi_module d && mi_iface_hash s == mi_iface_hash d) "mismatched static/dynamic pair"
  after <- mapM hashFile [src, staticHi, dynamicHi]
  require (after == [sourceBefore, sh, dh]) "changing inputs"
  staticRows <- traverse (usageRow "static") su
  dynamicRows <- traverse (usageRow "dynamic") du
  pure ("iface-evidence-v2" : Set.toAscList (Set.fromList (staticRows ++ dynamicRows)))
  where
    removeHadrianRts ("+RTS":"-O64M":"-RTS":xs) = xs
    removeHadrianRts (x:xs) = x : removeHadrianRts xs
    removeHadrianRts [] = []

-- The two ways can record different usage forms. Keep them separate so
-- the caller can reproduce the provider check for each way.
usageRow :: String -> Usage -> IO String
usageRow way UsageHomeModule{usg_unit_id,usg_mod_name,usg_mod_hash} =
  evidenceRow [way, "home", unitString usg_unit_id, moduleNameString usg_mod_name, show usg_mod_hash]
usageRow way UsagePackageModule{usg_mod,usg_mod_hash} =
  evidenceRow [way, "package", unitString (moduleUnit usg_mod),
               moduleNameString (moduleName usg_mod), show usg_mod_hash]
usageRow _ _ = fail "interface records non-interface inputs"

evidenceRow :: [String] -> IO String
evidenceRow fields = do
  require (all (not . any (`elem` "\t\r\n\0")) fields) "invalid evidence field"
  pure (intercalate "\t" fields)

{- Note [Certificate input snapshots]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Parse source pragmas from the bytes used for the source fingerprint.
Record the bytes that the interface reader decodes. Re-read the paths
before reporting success. The caller must bind the query to the exact
successful compile and its outputs.
-}

readFor :: HscEnv -> DynFlags -> FilePath -> IO (ModIface, Fingerprint, IfaceSelfRecomp)
readFor hsc flags path = do
  captured <- newIORef Nothing
  iface <- readBinIfaceWith (targetProfile flags) (hsc_NC hsc) CheckHiWay QuietBinIFace path $ \bytes decode -> do
    writeIORef captured (Just (fingerprintByteString bytes))
    decode
  before <- readIORef captured >>= maybe (fail "missing interface snapshot") pure
  require (mi_hsc_src iface == HsSrcFile) "nonordinary interface source kind"
  require (Map.null (getExtensibleFields (mi_ext_fields iface))) "opaque extension fields"
  require (mi_iface_hash iface == computeIfaceHash (mi_mod_hash iface) iface)
    "invalid full interface fingerprint"
  meta <- maybe (fail "no current self-recompilation evidence") pure (mi_self_recomp_info iface)
  pure (iface, before, meta)

hashFile :: FilePath -> IO Fingerprint
hashFile path = fingerprintByteString <$> BS.readFile path
#endif
