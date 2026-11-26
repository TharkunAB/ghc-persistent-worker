-- | Unix domain socket server loop and idle reaper for @ghc-worker-daemon@.
module CliWorker.Daemon (
  DaemonConfig (..),
  runDaemon,
) where

import CliWorker.Compiler (WorkerState, compileSingleModule, newWorkerState)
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
  modifyTVar',
  newTVarIO,
  readTVar,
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
import System.Posix.Signals (Handler (Catch), installHandler, sigINT, sigTERM)

-- | Runtime configuration for a persistent @ghc-worker-daemon@ process.
data DaemonConfig = DaemonConfig
  { dcSocketPath :: !FilePath
  , dcTopDir :: !(Maybe FilePath)
  , dcIdleTimeout :: !NominalDiffTime
  }
  deriving stock (Eq, Show)

-- | Start the persistent GHC worker daemon and serve requests until idle or signalled.
runDaemon :: DaemonConfig -> IO ()
runDaemon DaemonConfig {dcSocketPath, dcTopDir, dcIdleTimeout} = do
  ws <- newWorkerState dcTopDir
  activeClients <- newTVarIO (0 :: Int)
  now0 <- getCurrentTime
  lastActivity <- newTVarIO now0
  stopSignal <- newEmptyMVar

  let requestShutdown = void $ try @SomeException (putMVar stopSignal ())
  _ <- installHandler sigTERM (Catch requestShutdown) Nothing
  _ <- installHandler sigINT (Catch requestShutdown) Nothing

  withUnixListener dcSocketPath \listenSock -> do
    -- Spawn the idle reaper thread.
    _ <- forkIOWithUnmask \unmask ->
      unmask (reaperLoop dcIdleTimeout activeClients lastActivity requestShutdown)

    -- Spawn the accept loop; main thread blocks on stopSignal so socket cleanup runs.
    _ <- forkIOWithUnmask \unmask ->
      unmask (acceptLoop ws listenSock activeClients lastActivity requestShutdown)

    takeMVar stopSignal

reaperLoop ::
  NominalDiffTime ->
  TVar Int ->
  TVar UTCTime ->
  IO () ->
  IO ()
reaperLoop idleLimit activeVar lastVar triggerStop =
  forever do
    threadDelay 10_000_000
    now <- getCurrentTime
    idleExpired <- atomically do
      active <- readTVar activeVar
      lastTime <- readTVar lastVar
      pure (active == 0 && diffUTCTime now lastTime >= idleLimit)
    when idleExpired triggerStop

acceptLoop ::
  WorkerState ->
  SocketFd ->
  TVar Int ->
  TVar UTCTime ->
  IO () ->
  IO ()
acceptLoop ws listenSock activeVar lastVar triggerStop =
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
            ( unmask (serveClient ws clientSock lastVar)
                `finally` do
                  now <- getCurrentTime
                  atomically do
                    writeTVar lastVar now
                    modifyTVar' activeVar (\n -> n - 1)
                  closeSocketFd clientSock
            )
          pure ()

serveClient :: WorkerState -> SocketFd -> TVar UTCTime -> IO ()
serveClient ws clientSock lastVar = do
  now0 <- getCurrentTime
  atomically (writeTVar lastVar now0)
  eReq <- try @SomeException (recvRequest clientSock)
  case eReq of
    Left ex
      | Just (SomeAsyncException _) <- fromException ex -> throwIO ex
      | otherwise -> pure ()
    Right req -> do
      eResp <- try @SomeException (compileSingleModule ws req)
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
