{-# LANGUAGE OverloadedStrings #-}

-- | Topological wave-based parallel test runner backed by an STM worker pool,
-- per-repository timeout enforcement with process-group cleanup, combined
-- stdout/stderr capture, and optional failure log persistence.
module Ripple.Runner
  ( runTestWaves
  , runTestWavesStreaming
  , selectTestCommand
  , selectTestCommandWith
  , runCommandWithTimeout
  , runCommandWithTimeoutStreaming
  , sanitizeRepoId
  ) where

import Control.Concurrent (ThreadId, forkIO, killThread, threadDelay)
import Control.Concurrent.MVar
  ( MVar
  , newEmptyMVar
  , newMVar
  , readMVar
  , takeMVar
  , tryPutMVar
  , tryReadMVar
  , withMVar
  )
import Control.Concurrent.STM
import Control.Exception (IOException, SomeException, catch, finally)
import Control.Monad (forM_, replicateM_, unless, void, when)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.IORef (modifyIORef', newIORef, readIORef, writeIORef)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TEE
import GHC.Clock (getMonotonicTimeNSec)
import System.Directory (createDirectoryIfMissing, findExecutable)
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
  ( formatCommandLabel
  , normalizeNewlines
  , prepareSubprocess
  , resolveMakeCommand
  , stripBom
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
    RunMakeTest          -> Just (makeExe, ["test"], T.pack makeExe <> " test")
    RunHlcTest dir       -> Just ("hlc", ["test", dir], "hlc test " <> T.pack dir)
    RunCommand exe args  -> Just (exe, args, formatCommandLabel exe args)
    SkipNoTestTarget     -> Nothing

-- | Execute repository tests wave by wave in strict topological order, running
-- independent repositories within each wave concurrently up to @roJobs@.
runTestWaves
  :: RunnerOpts
  -> DepGraph
  -> [[RepoId]]
  -> Map RepoId Text          -- ^ Pre-computed skip reasons (e.g. covered monorepo container)
  -> (RepoRunResult -> IO ()) -- ^ Live progress callback invoked as each repo finishes
  -> IO [RepoRunResult]
runTestWaves opts graph waves preSkipMap onResult =
  runTestWavesStreaming
    opts
    graph
    waves
    preSkipMap
    (\_ _ _ -> pure ())
    (\_ _ -> pure ())
    onResult

-- | Execute repository tests wave by wave in strict topological order,
-- invoking optional start and per-line streaming callbacks when @roStream@ is
-- enabled. All callbacks are serialized through a shared lock so concurrent
-- workers within a wave never interleave output lines.
runTestWavesStreaming
  :: RunnerOpts
  -> DepGraph
  -> [[RepoId]]
  -> Map RepoId Text                  -- ^ Pre-computed skip reasons (e.g. covered monorepo container)
  -> (Int -> RepoId -> Text -> IO ()) -- ^ Start callback @(waveIdx, repoId, cmdLabel)@ when streaming
  -> (RepoId -> Text -> IO ())        -- ^ Streamed output line callback @(repoId, line)@ when streaming
  -> (RepoRunResult -> IO ())         -- ^ Completion callback invoked as each repo finishes
  -> IO [RepoRunResult]
runTestWavesStreaming opts graph waves preSkipMap onStart onStreamLine onResult = do
  makeExe    <- resolveMakeCommand
  abortVar   <- newTVarIO False
  failedVar  <- newTVarIO Set.empty
  resultsVar <- newTVarIO []
  cbLock     <- newMVar ()
  forM_ (zip [0 :: Int ..] waves) $ \(waveIdx, waveRepos) ->
    runWave
      opts
      makeExe
      graph
      waveIdx
      waveRepos
      preSkipMap
      abortVar
      failedVar
      resultsVar
      cbLock
      onStart
      onStreamLine
      onResult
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
  -> (Int -> RepoId -> Text -> IO ())
  -> (RepoId -> Text -> IO ())
  -> (RepoRunResult -> IO ())
  -> IO ()
runWave _ _ _ _ [] _ _ _ _ _ _ _ _ = pure ()
runWave opts makeExe graph waveIdx waveRepos preSkipMap abortVar failedVar resultsVar cbLock onStart onStreamLine onResult = do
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
          res <- executeRepo opts makeExe graph waveIdx rid preSkipMap abortVar failedVar cbLock onStart onStreamLine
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
  -> MVar ()
  -> (Int -> RepoId -> Text -> IO ())
  -> (RepoId -> Text -> IO ())
  -> IO RepoRunResult
executeRepo opts makeExe graph waveIdx rid preSkipMap abortVar failedVar cbLock onStart onStreamLine = do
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
                  let cmdOverride = Map.lookup rid (roRepoCommands opts)
                      mCmd = case cmdOverride of
                               Just spec -> Just spec
                               Nothing   -> selectTestCommandWith makeExe info
                  in case mCmd of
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
                          let effectiveTimeout =
                                Map.findWithDefault (roTimeoutSec opts) rid (roRepoTimeouts opts)
                          when (roStream opts) $
                            withMVar cbLock (\() -> onStart waveIdx rid cmdLabel)
                          let mStreamCb =
                                if roStream opts
                                  then Just (\line -> withMVar cbLock (\() -> onStreamLine rid line))
                                  else Nothing
                          (status, durSec, combinedOut) <-
                            runCommandWithTimeoutStreaming (riPath info) exe args effectiveTimeout mStreamCb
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
runCommandWithTimeout workDir exe args timeoutSec =
  runCommandWithTimeoutStreaming workDir exe args timeoutSec Nothing

-- | Execute a subprocess in @workDir@ with combined stdout/stderr capture,
-- optional live per-line streaming callback, and a wall-clock timeout in
-- seconds. On timeout, terminates the child process tree via
-- 'Ripple.Platform.terminateProcessTree' before reaping the process and
-- cleaning up reader threads without blocking.
runCommandWithTimeoutStreaming
  :: FilePath
  -> FilePath
  -> [String]
  -> Int
  -> Maybe (Text -> IO ())
  -> IO (RunStatus, Double, Text)
runCommandWithTimeoutStreaming workDir exe args timeoutSec mOnLine = do
  t0 <- getMonotonicTimeNSec
  resolvedExe <- fromMaybe exe <$> (findExecutable exe `catch` (\(_ :: IOException) -> pure Nothing))
  let cp = prepareSubprocess (proc resolvedExe args)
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
      mSerializedLine <- case mOnLine of
        Nothing -> pure Nothing
        Just onLine -> do
          lineLock <- newMVar ()
          pure (Just (\line -> withMVar lineLock (\() -> onLine line)))
      outVar <- newEmptyMVar
      errVar <- newEmptyMVar
      outTid <- forkIO (drainHandleStreaming mOut mSerializedLine outVar)
      errTid <- forkIO (drainHandleStreaming mErr mSerializedLine errVar)
      doneVar <- newEmptyMVar
      waitTid <- forkIO $ do
        ec <- waitForProcess ph
        void (tryPutMVar doneVar (Just ec))
      timerTid <- forkIO $ do
        delaySeconds (max 1 timeoutSec)
        void (tryPutMVar doneVar Nothing)
      outcome <- takeMVar doneVar
      (status, outBs, errBs) <- case outcome of
        Just ExitSuccess -> do
          killThread timerTid
          o <- readMVar outVar
          e <- readMVar errVar
          pure (StatusPass, o, e)
        Just (ExitFailure code) -> do
          killThread timerTid
          o <- readMVar outVar
          e <- readMVar errVar
          pure (StatusFail code, o, e)
        Nothing -> do
          terminateProcessTree ph
          void (waitForProcess ph `catch` (\(_ :: SomeException) -> pure (ExitFailure 124)))
          killThread waitTid
          o <- readWithGrace 250000 outTid outVar
          e <- readWithGrace 250000 errTid errVar
          pure (StatusTimeout, o, e)
      t1 <- getMonotonicTimeNSec
      let combined = combineOutputs outBs errBs
      pure (status, elapsedSec t0 t1, combined)

readWithGrace :: Int -> ThreadId -> MVar ByteString -> IO ByteString
readWithGrace graceMicros tid var = do
  mVal <- tryReadMVar var
  case mVal of
    Just bs -> pure bs
    Nothing -> do
      gate <- newEmptyMVar
      waiter <- forkIO $ do
        bs <- readMVar var
        void (tryPutMVar gate (Just bs))
      guardTid <- forkIO $ do
        threadDelay graceMicros
        void (tryPutMVar gate Nothing)
      res <- takeMVar gate
      case res of
        Just bs -> do
          killThread guardTid
          pure bs
        Nothing -> do
          killThread waiter
          killThread tid
          readMVar var

drainHandleStreaming
  :: Maybe Handle
  -> Maybe (Text -> IO ())
  -> MVar ByteString
  -> IO ()
drainHandleStreaming Nothing _ var = void (tryPutMVar var BS.empty)
drainHandleStreaming (Just h) mOnLine var = do
  accRef <- newIORef []
  let finish = do
        hClose h `catch` (\(_ :: IOException) -> pure ())
        chunks <- readIORef accRef
        void (tryPutMVar var (BS.concat (reverse chunks)))
  case mOnLine of
    Nothing ->
      finally
        (do
          let loop = do
                chunk <- BS.hGetSome h 4096
                if BS.null chunk
                  then pure ()
                  else do
                    modifyIORef' accRef (chunk :)
                    loop
          loop `catch` (\(_ :: IOException) -> pure ())
        )
        finish
    Just onLine -> do
      pendingRef <- newIORef BS.empty
      firstRef   <- newIORef True
      finally
        (do
          let emitLine rawLine = do
                isFirst <- readIORef firstRef
                when isFirst $ writeIORef firstRef False
                let decoded = TE.decodeUtf8With TEE.lenientDecode rawLine
                    txt = if isFirst then stripBom decoded else decoded
                onLine txt `catch` (\(_ :: IOException) -> pure ())
              flushPending = do
                remBs <- readIORef pendingRef
                unless (BS.null remBs) $ do
                  writeIORef pendingRef BS.empty
                  emitLine remBs
              loop prevCR = do
                chunk <- BS.hGetSome h 4096
                if BS.null chunk
                  then flushPending
                  else do
                    modifyIORef' accRef (chunk :)
                    curPending <- readIORef pendingRef
                    let (ls, nextPending, nextCR) = extractLines curPending prevCR chunk
                    writeIORef pendingRef nextPending
                    forM_ ls emitLine
                    loop nextCR
          loop False `catch` (\(_ :: IOException) -> flushPending)
        )
        finish

-- | Incrementally split incoming bytes into complete raw lines, normalizing
-- @\\r\\n@, @\\n@, and @\\r@ across arbitrary chunk boundaries.
extractLines
  :: ByteString
  -> Bool
  -> ByteString
  -> ([ByteString], ByteString, Bool)
extractLines pending0 prevCR0 chunk0
  | BS.null chunk0 = ([], pending0, prevCR0)
  | otherwise =
      let chunk1 = case BS.uncons chunk0 of
                     Just (10, rest) | prevCR0 -> rest
                     _                         -> chunk0
          (acc, remBs, endsCR) = go [] pending0 chunk1
      in (reverse acc, remBs, endsCR)
  where
    go :: [ByteString] -> ByteString -> ByteString -> ([ByteString], ByteString, Bool)
    go acc pending bs
      | BS.null bs = (acc, pending, False)
      | otherwise =
          let (seg, rest) = BS.break (\w -> w == 10 || w == 13) bs
          in case BS.uncons rest of
               Nothing ->
                 let nextPending = if BS.null pending then seg else pending <> seg
                 in (acc, nextPending, False)
               Just (sep, after) ->
                 let line = if BS.null pending then seg else pending <> seg
                 in if sep == 13
                      then case BS.uncons after of
                        Nothing           -> (line : acc, BS.empty, True)
                        Just (10, after2) -> go (line : acc) BS.empty after2
                        Just _            -> go (line : acc) BS.empty after
                      else go (line : acc) BS.empty after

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
