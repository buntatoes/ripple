{-# LANGUAGE OverloadedStrings #-}

-- | Topological wave-based parallel test runner backed by an STM worker pool,
-- per-repository timeout enforcement with process-group cleanup, combined
-- stdout/stderr capture, and optional failure log persistence.
module Ripple.Runner
  ( runTestWaves
  , selectTestCommand
  , selectTestCommandWith
  , runCommandWithTimeout
  , sanitizeRepoId
  ) where

import Control.Concurrent (forkIO, killThread, threadDelay)
import Control.Concurrent.MVar (MVar, newEmptyMVar, newMVar, putMVar, takeMVar, tryPutMVar, withMVar)
import Control.Concurrent.STM
import Control.Exception (IOException, SomeException, catch, finally)
import Control.Monad (forM_, replicateM_, void, when)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TEE
import GHC.Clock (getMonotonicTimeNSec)
import System.Directory (createDirectoryIfMissing)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (Handle, hClose)
import System.Process
  ( CreateProcess (..)
  , StdStream (..)
  , createProcess
  , proc
  , waitForProcess
  )

import Ripple.Graph (upstreamOf)
import Ripple.Platform
  ( normalizeNewlines
  , prepareSubprocess
  , resolveMakeCommand
  , terminateProcessTree
  )
import Ripple.Types

-- | Select the test command to execute for a repository using the default
-- @make@ executable name.
selectTestCommand :: RepoInfo -> Maybe (FilePath, [String], Text)
selectTestCommand = selectTestCommandWith "make"

-- | Select the test command to execute for a repository using the resolved
-- platform Make executable (e.g. @gmake@ on FreeBSD or @mingw32-make@ on
-- Windows).
selectTestCommandWith :: FilePath -> RepoInfo -> Maybe (FilePath, [String], Text)
selectTestCommandWith makeExe info =
  case riTestPlan info of
    RunMakeTest      -> Just (makeExe, ["test"], T.pack makeExe <> " test")
    RunHlcTest dir   -> Just ("hlc", ["test", dir], "hlc test " <> T.pack dir)
    SkipNoTestTarget -> Nothing

-- | Execute repository tests wave by wave in strict topological order, running
-- independent repositories within each wave concurrently up to @roJobs@.
runTestWaves
  :: RunnerOpts
  -> DepGraph
  -> [[RepoId]]
  -> Map RepoId Text          -- ^ Pre-computed skip reasons (e.g. covered monorepo container)
  -> (RepoRunResult -> IO ()) -- ^ Live progress callback invoked as each repo finishes
  -> IO [RepoRunResult]
runTestWaves opts graph waves preSkipMap onResult = do
  makeExe    <- resolveMakeCommand
  abortVar   <- newTVarIO False
  failedVar  <- newTVarIO Set.empty
  resultsVar <- newTVarIO []
  cbLock     <- newMVar ()
  forM_ (zip [0 :: Int ..] waves) $ \(waveIdx, waveRepos) ->
    runWave opts makeExe graph waveIdx waveRepos preSkipMap abortVar failedVar resultsVar cbLock onResult
  reverse <$> readTVarIO resultsVar

runWave
  :: RunnerOpts
  -> FilePath
  -> DepGraph
  -> Int
  -> [RepoId]
  -> Map RepoId Text
  -> TVar Bool
  -> TVar (Set RepoId)
  -> TVar [RepoRunResult]
  -> MVar ()
  -> (RepoRunResult -> IO ())
  -> IO ()
runWave _ _ _ _ [] _ _ _ _ _ _ = pure ()
runWave opts makeExe graph waveIdx waveRepos preSkipMap abortVar failedVar resultsVar cbLock onResult = do
  let jobs        = max 1 (roJobs opts)
      workerCount = min jobs (length waveRepos)
  queue     <- newTQueueIO
  activeVar <- newTVarIO workerCount
  atomically $ forM_ waveRepos (writeTQueue queue)
  replicateM_ workerCount $
    forkIO $
      workerLoop queue
        `finally` atomically (modifyTVar' activeVar (subtract 1))
  atomically $ do
    active <- readTVar activeVar
    check (active == 0)
  where
    workerLoop :: TQueue RepoId -> IO ()
    workerLoop q = do
      mRid <- atomically (tryReadTQueue q)
      case mRid of
        Nothing  -> pure ()
        Just rid -> do
          res <- executeRepo opts makeExe graph waveIdx rid preSkipMap abortVar failedVar
          atomically $ do
            modifyTVar' resultsVar (res :)
            when (isRunFailure (rrStatus res)) $ do
              modifyTVar' failedVar (Set.insert rid)
              when (roFailFast opts) $ writeTVar abortVar True
          withMVar cbLock (\() -> onResult res)
          workerLoop q

executeRepo
  :: RunnerOpts
  -> FilePath
  -> DepGraph
  -> Int
  -> RepoId
  -> Map RepoId Text
  -> TVar Bool
  -> TVar (Set RepoId)
  -> IO RepoRunResult
executeRepo opts makeExe graph waveIdx rid preSkipMap abortVar failedVar = do
  aborted <- readTVarIO abortVar
  if aborted
    then pure (mkSkipped rid waveIdx "aborted (--fail-fast)")
    else
      case Map.lookup rid preSkipMap of
        Just reason -> pure (mkSkipped rid waveIdx reason)
        Nothing -> do
          failedSet <- readTVarIO failedVar
          let upstreams  = upstreamOf graph rid
              failedDeps = Set.toList (Set.intersection upstreams failedSet)
          if not (null failedDeps)
            then
              let reason = "upstream failed (" <> T.intercalate ", " failedDeps <> ")"
              in pure (mkSkipped rid waveIdx reason)
            else
              case Map.lookup rid (dgNodes graph) of
                Nothing -> pure (mkSkipped rid waveIdx "not found in graph")
                Just info ->
                  case selectTestCommandWith makeExe info of
                    Nothing -> pure (mkSkipped rid waveIdx "no test target")
                    Just (exe, args, cmdLabel)
                      | roDryRun opts ->
                          pure RepoRunResult
                            { rrRepoId      = rid
                            , rrWave        = waveIdx
                            , rrStatus      = StatusDryRun
                            , rrCommand     = cmdLabel
                            , rrDurationSec = 0.0
                            , rrOutput      = ""
                            , rrLogPath     = Nothing
                            }
                      | otherwise -> do
                          (status, durSec, combinedOut) <-
                            runCommandWithTimeout (riPath info) exe args (roTimeoutSec opts)
                          mLog <-
                            if isRunFailure status
                              then maybeWriteLog (roKeepLogs opts) rid waveIdx cmdLabel status durSec combinedOut
                              else pure Nothing
                          pure RepoRunResult
                            { rrRepoId      = rid
                            , rrWave        = waveIdx
                            , rrStatus      = status
                            , rrCommand     = cmdLabel
                            , rrDurationSec = durSec
                            , rrOutput      = combinedOut
                            , rrLogPath     = mLog
                            }

mkSkipped :: RepoId -> Int -> Text -> RepoRunResult
mkSkipped rid waveIdx reason = RepoRunResult
  { rrRepoId      = rid
  , rrWave        = waveIdx
  , rrStatus      = StatusSkipped reason
  , rrCommand     = "-"
  , rrDurationSec = 0.0
  , rrOutput      = ""
  , rrLogPath     = Nothing
  }

maybeWriteLog
  :: Maybe FilePath
  -> RepoId
  -> Int
  -> Text
  -> RunStatus
  -> Double
  -> Text
  -> IO (Maybe FilePath)
maybeWriteLog Nothing _ _ _ _ _ _ = pure Nothing
maybeWriteLog (Just logDir) rid waveIdx cmdLabel status durSec body =
  (do
    createDirectoryIfMissing True logDir
    let path = logDir </> (sanitizeRepoId rid <> ".log")
        header = T.unlines
          [ "repo: " <> rid
          , "wave: " <> T.pack (show waveIdx)
          , "command: " <> cmdLabel
          , "status: " <> T.pack (show status)
          , "duration_sec: " <> T.pack (show durSec)
          , "------------------------------------------------------------"
          ]
    BS.writeFile path (TE.encodeUtf8 (header <> body))
    pure (Just path)
  ) `catch` (\(_ :: IOException) -> pure Nothing)

-- | Convert a 'RepoId' into a flat, filesystem-safe filename stem.
sanitizeRepoId :: RepoId -> FilePath
sanitizeRepoId =
  T.unpack
    . T.replace ":" "_"
    . T.replace "\\" "__"
    . T.replace "/" "__"
    . T.replace " " "_"

-- | Execute a subprocess in @workDir@ with combined stdout/stderr capture and
-- a wall-clock timeout in seconds. On timeout, terminates the child process
-- tree via 'Ripple.Platform.terminateProcessTree' before reaping the process.
runCommandWithTimeout
  :: FilePath
  -> FilePath
  -> [String]
  -> Int
  -> IO (RunStatus, Double, Text)
runCommandWithTimeout workDir exe args timeoutSec = do
  t0 <- getMonotonicTimeNSec
  let cp = prepareSubprocess (proc exe args)
        { cwd     = Just workDir
        , std_in  = CreatePipe
        , std_out = CreatePipe
        , std_err = CreatePipe
        }
  createRes <- (Right <$> createProcess cp)
    `catch` (\(e :: IOException) -> pure (Left (T.pack (show e))))
  case createRes of
    Left errMsg -> do
      t1 <- getMonotonicTimeNSec
      pure (StatusFail 127, elapsedSec t0 t1, "failed to launch command: " <> errMsg <> "\n")
    Right (mIn, mOut, mErr, ph) -> do
      forM_ mIn (\h -> hClose h `catch` (\(_ :: IOException) -> pure ()))
      outVar <- newEmptyMVar
      errVar <- newEmptyMVar
      _ <- forkIO (drainHandle mOut outVar)
      _ <- forkIO (drainHandle mErr errVar)
      doneVar <- newEmptyMVar
      waitTid <- forkIO $ do
        ec <- waitForProcess ph
        void (tryPutMVar doneVar (Just ec))
      timerTid <- forkIO $ do
        delaySeconds (max 1 timeoutSec)
        void (tryPutMVar doneVar Nothing)
      outcome <- takeMVar doneVar
      status <- case outcome of
        Just ExitSuccess -> do
          killThread timerTid
          pure StatusPass
        Just (ExitFailure code) -> do
          killThread timerTid
          pure (StatusFail code)
        Nothing -> do
          terminateProcessTree ph
          void (waitForProcess ph `catch` (\(_ :: SomeException) -> pure (ExitFailure 124)))
          killThread waitTid
          pure StatusTimeout
      outBs <- takeMVar outVar
      errBs <- takeMVar errVar
      t1 <- getMonotonicTimeNSec
      let combined = combineOutputs outBs errBs
      pure (status, elapsedSec t0 t1, combined)

drainHandle :: Maybe Handle -> MVar ByteString -> IO ()
drainHandle Nothing var = putMVar var BS.empty
drainHandle (Just h) var = do
  bs <- BS.hGetContents h `catch` (\(_ :: IOException) -> pure BS.empty)
  hClose h `catch` (\(_ :: IOException) -> pure ())
  putMVar var bs

combineOutputs :: ByteString -> ByteString -> Text
combineOutputs outBs errBs =
  let outTxt = normalizeNewlines (TE.decodeUtf8With TEE.lenientDecode outBs)
      errTxt = normalizeNewlines (TE.decodeUtf8With TEE.lenientDecode errBs)
  in case (T.null outTxt, T.null errTxt) of
       (True,  True)  -> ""
       (False, True)  -> outTxt
       (True,  False) -> errTxt
       (False, False) ->
         if T.isSuffixOf "\n" outTxt
           then outTxt <> errTxt
           else outTxt <> "\n" <> errTxt

delaySeconds :: Int -> IO ()
delaySeconds n
  | n <= 0 = pure ()
  | n <= 60 = threadDelay (n * 1000000)
  | otherwise = do
      threadDelay (60 * 1000000)
      delaySeconds (n - 60)

elapsedSec :: Integral a => a -> a -> Double
elapsedSec t0 t1 = fromIntegral (t1 - t0) / 1.0e9
