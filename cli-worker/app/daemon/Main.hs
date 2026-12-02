module Main (main) where

import CliWorker.Daemon (DaemonConfig (..), runDaemon)
import CliWorker.IfaceCapability (ifaceCapabilityVersion, runIfaceCapability)
import CliWorker.Socket (ignoreSigPipe)
import GHC.Version (cProjectVersion)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (BufferMode (LineBuffering), hPutStrLn, hSetBuffering, stderr, stdout)
import Text.Read (readMaybe)

parseArgs :: [String] -> Either String DaemonConfig
parseArgs =
  go
    DaemonConfig
      { dcSocketPath = ""
      , dcTopDir = Nothing
      , dcIdleTimeout = 120
      , dcMaxRequests = 150
      , dcMaxRssMb = 1024
      }
  where
    go cfg = \case
      []
        | null cfg.dcSocketPath -> Left "missing required --socket <path>"
        | otherwise -> Right cfg
      "--socket" : p : rest ->
        go cfg {dcSocketPath = p} rest
      "--topdir" : d : rest ->
        go cfg {dcTopDir = Just d} rest
      "--idle-timeout" : s : rest ->
        case readMaybe @Int s of
          Just sec | sec > 0 -> go cfg {dcIdleTimeout = fromIntegral sec} rest
          _ -> Left ("invalid --idle-timeout value: " ++ s)
      "--max-requests" : s : rest ->
        case readMaybe @Int s of
          Just n | n >= 0 -> go cfg {dcMaxRequests = n} rest
          _ -> Left ("invalid --max-requests value: " ++ s)
      "--max-rss-mb" : s : rest ->
        case readMaybe @Int s of
          Just mb | mb >= 0 -> go cfg {dcMaxRssMb = mb} rest
          _ -> Left ("invalid --max-rss-mb value: " ++ s)
      flag : _ ->
        Left ("unknown argument: " ++ flag)

main :: IO ()
main = do
  ignoreSigPipe
  hSetBuffering stdout LineBuffering
  hSetBuffering stderr LineBuffering
  args <- getArgs
  case args of
    ["--ghc-api-version"] -> putStrLn cProjectVersion
    ["--iface-capability-version"] -> print ifaceCapabilityVersion
    "fingerprint" : _ -> runIfaceCapability args
    "certify" : _ -> runIfaceCapability args
    _ -> case parseArgs args of
      Left err -> do
        hPutStrLn stderr ("ghc-worker-daemon: " ++ err)
        exitFailure
      Right cfg ->
        runDaemon cfg
