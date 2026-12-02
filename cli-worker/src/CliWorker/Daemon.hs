-- | Unix domain socket server loop and idle reaper for @ghc-worker-daemon@.
module CliWorker.Daemon (
  DaemonConfig (..),
  runDaemon,
) where

import CliWorker.Compiler (WorkerState, compileSingleModule, newWorkerState, workerNeedsRecycle)
import CliWorker.Socket (
  CompileResponse (..),
  SocketFd,
  acceptClient,
  closeSocketFd,
  recvRequest,
  sendResponse,
  withUnixListener,
 )
import Control.Concurrent (forkIOWithUnmask, threadDelay)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Concurrent.STM (
  TVar,
  atomically,
  check,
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
  finally,
  mask_,
  throwIO,
  try,
 )
import Control.Monad (forever, void, when)
import Data.ByteString.Char8 qualified as BS8
import Data.Time (NominalDiffTime, UTCTime, diffUTCTime, getCurrentTime)
import System.IO.Error (tryIOError)
import System.Mem (performMajorGC)
import System.Posix.Signals (Handler (Catch), installHandler, sigINT, sigTERM)

-- | Runtime configuration for a persistent @ghc-worker-daemon@ process.
data DaemonConfig = DaemonConfig
  { dcSocketPath :: !FilePath
  , dcTopDir :: !(Maybe FilePath)
  , dcIdleTimeout :: !NominalDiffTime
  , dcMaxRequests :: !Int
  , dcMaxRssMb :: !Int
  }
  deriving stock (Eq, Show)

-- | Start the persistent GHC worker daemon and serve requests until idle,
-- recycled, or signalled.
runDaemon :: DaemonConfig -> IO ()
runDaemon DaemonConfig {dcSocketPath, dcTopDir, dcIdleTimeout, dcMaxRequests, dcMaxRssMb} = do
  ws <- newWorkerState dcTopDir
  activeClients <- newTVarIO (0 :: Int)
  completedReqs <- newTVarIO (0 :: Int)
  gcPending <- newTVarIO False
  listenerClosed <- newTVarIO False
  now0 <- getCurrentTime
  lastActivity <- newTVarIO now0
  stopSignal <- newEmptyMVar

  let requestShutdown = void $ try @SomeException (putMVar stopSignal ())
  _ <- installHandler sigTERM (Catch requestShutdown) Nothing
  _ <- installHandler sigINT (Catch requestShutdown) Nothing

  withUnixListener dcSocketPath \listenSock -> do
    -- Spawn the idle reaper thread.
    _ <- forkIOWithUnmask \unmask ->
      unmask (reaperLoop dcIdleTimeout activeClients lastActivity gcPending requestShutdown)

    -- Spawn the accept loop; main thread blocks on stopSignal so socket cleanup runs.
    _ <- forkIOWithUnmask \unmask ->
      unmask
        ( acceptLoop
            ws
            listenSock
            listenerClosed
            activeClients
            completedReqs
            gcPending
            lastActivity
            dcMaxRequests
            dcMaxRssMb
            requestShutdown
        )

    takeMVar stopSignal

  atomically (writeTVar listenerClosed True)

  -- Wait for any in-flight request to finish sending its response before exiting.
  atomically do
    active <- readTVar activeClients
    when (active > 0) retry

reaperLoop ::
  NominalDiffTime ->
  TVar Int ->
  TVar UTCTime ->
  TVar Bool ->
  IO () ->
  IO ()
reaperLoop idleLimit activeVar lastVar gcPendingVar triggerStop =
  forever do
    threadDelay 5_000_000
    now <- getCurrentTime
    (idleExpired, shouldIdleGc) <- atomically do
      active <- readTVar activeVar
      lastTime <- readTVar lastVar
      gcPending <- readTVar gcPendingVar
      let idleFor = diffUTCTime now lastTime
          expired = active == 0 && idleFor >= idleLimit
          doGc = not expired && active == 0 && gcPending && idleFor >= 10
      when doGc (writeTVar gcPendingVar False)
      pure (expired, doGc)
    when shouldIdleGc performMajorGC
    when idleExpired triggerStop

readCurrentRssMb :: IO (Maybe Int)
readCurrentRssMb = do
  eBs <- tryIOError (BS8.readFile "/proc/self/status")
  pure case eBs of
    Right bs -> findRss (BS8.lines bs)
    Left _ -> Nothing
  where
    prefix = BS8.pack "VmRSS:"
    findRss [] = Nothing
    findRss (line : rest)
      | Just tailBs <- BS8.stripPrefix prefix line
      , kbBs : _ <- BS8.words tailBs
      , Just (kb, remBs) <- BS8.readInt kbBs
      , BS8.null remBs =
          Just (kb `div` 1024)
      | otherwise = findRss rest

acceptLoop ::
  WorkerState ->
  SocketFd ->
  TVar Bool ->
  TVar Int ->
  TVar Int ->
  TVar Bool ->
  TVar UTCTime ->
  Int ->
  Int ->
  IO () ->
  IO ()
acceptLoop ws listenSock listenerClosedVar activeVar completedVar gcPendingVar lastVar maxReqs maxRssMb triggerStop =
  forever do
    eClient <- try @SomeException (acceptClient listenSock)
    case eClient of
      Left ex
        | Just (SomeAsyncException _) <- fromException ex -> throwIO ex
        | otherwise -> triggerStop
      Right clientSock ->
        mask_ do
          atomically (modifyTVar' activeVar (+ 1))
          _ <- forkIOWithUnmask \unmask ->
            ( unmask (serveClient ws listenerClosedVar clientSock lastVar triggerStop)
                `finally` do
                  closeSocketFd clientSock
                  now <- getCurrentTime
                  (active', completed') <- atomically do
                    writeTVar lastVar now
                    writeTVar gcPendingVar True
                    completed <- (+ 1) <$> readTVar completedVar
                    writeTVar completedVar completed
                    active <- (\n -> n - 1) <$> readTVar activeVar
                    writeTVar activeVar active
                    pure (active, completed)
                  when (active' == 0) do
                    tainted <- workerNeedsRecycle ws
                    let reqLimitHit = tainted || (maxReqs > 0 && completed' >= maxReqs)
                    if reqLimitHit
                      then triggerStop
                      else do
                        let periodicGc = completed' `rem` 16 == 0
                        mbRss0 <- if maxRssMb > 0 then readCurrentRssMb else pure Nothing
                        let highRss = maybe False (\r -> r * 2 >= maxRssMb) mbRss0
                        when (periodicGc || highRss) do
                          performMajorGC
                          atomically (writeTVar gcPendingVar False)
                        when (maxRssMb > 0) do
                          mbRss1 <-
                            if periodicGc || highRss
                              then readCurrentRssMb
                              else pure mbRss0
                          when (maybe False (>= maxRssMb) mbRss1) triggerStop
            )
          pure ()

serveClient :: WorkerState -> TVar Bool -> SocketFd -> TVar UTCTime -> IO () -> IO ()
serveClient ws listenerClosedVar clientSock lastVar triggerStop = do
  now0 <- getCurrentTime
  atomically (writeTVar lastVar now0)
  eReq <- try @SomeException (recvRequest clientSock)
  case eReq of
    Left ex
      | Just (SomeAsyncException _) <- fromException ex -> throwIO ex
      | otherwise -> pure ()
    Right req -> do
      eResp <- try @SomeException (compileSingleModule ws req)
      -- If this request loaded process-global dynamic objects, wait until the
      -- listener socket is closed and unlinked before replying so the next
      -- sequential client spawns a clean daemon instead of racing into this one.
      tainted <- workerNeedsRecycle ws
      when tainted do
        triggerStop
        atomically (readTVar listenerClosedVar >>= check)
      case eResp of
        Right resp -> void $ try @SomeException (sendResponse clientSock resp)
        Left ex
          | Just (SomeAsyncException _) <- fromException ex -> throwIO ex
          | otherwise -> do
              let errResp =
                    CompileResponse
                      { respExitCode = 1
                      , respStdout = mempty
                      , respStderr = BS8.pack ("ghc-worker-daemon: " ++ displayException ex ++ "\n")
                      }
              void $ try @SomeException (sendResponse clientSock errResp)
