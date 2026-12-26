{-# LANGUAGE OverloadedStrings #-}

-- | Workspace scanner that discovers depth-1 Git repositories and depth-2
-- nested H packages, parses @h.toml@ / @Makefile@ / @CHANGELOG.md@, and
-- gathers Git telemetry in parallel via an STM worker pool.
module Ripple.Discovery
  ( discoverWorkspace
  , readTextFileSafe
  ) where

import Control.Concurrent (forkIO)
import Control.Concurrent.STM
import Control.Exception (IOException, catch, finally)
import Control.Monad (filterM, forM, forM_, replicateM_)
import qualified Data.ByteString as BS
import Data.List (sort, sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TEE
import System.Directory
  ( canonicalizePath
  , doesDirectoryExist
  , doesFileExist
  , doesPathExist
  , listDirectory
  )
import System.FilePath ((</>))

import Ripple.Git (collectGitInfo)
import Ripple.Manifest
  ( hasMakeTestTarget
  , parseChangelog
  , parseHManifest
  , parseWorkspaceConfig
  )
import Ripple.Platform (normalizeRepoId)
import Ripple.Types

data Candidate = Candidate
  { candId       :: RepoId
  , candPath     :: FilePath
  , candParent   :: Maybe RepoId
  , candIsNested :: Bool
  , candHasGit   :: Bool
  } deriving (Eq, Show)

-- | Discover all repositories and nested H packages under @rootDir@, plus
-- optional @.ripple.conf@ settings.
discoverWorkspace :: FilePath -> IO ([RepoInfo], WorkspaceConfig)
discoverWorkspace rootDir = do
  rootAbs <- canonicalizePath rootDir
  cfgTxt  <- readTextFileSafe (rootAbs </> ".ripple.conf")
  let cfg = maybe defaultWorkspaceConfig parseWorkspaceConfig cfgTxt
  entries <- listDirSafe rootAbs
  topCandidates <- fmap concat $ forM (sort entries) $ \name -> do
    if isIgnoredTopEntry name
      then pure []
      else do
        let p = rootAbs </> name
        isDir <- doesDirectoryExistSafe p
        if not isDir
          then pure []
          else do
            hasGit   <- doesPathExistSafe (p </> ".git")
            hasHtoml <- doesFileExistSafe (p </> "h.toml")
            if not (hasGit || hasHtoml)
              then pure []
              else do
                let parentId = normalizeRepoId (T.pack name)
                    topCand  = Candidate
                      { candId       = parentId
                      , candPath     = p
                      , candParent   = Nothing
                      , candIsNested = False
                      , candHasGit   = hasGit
                      }
                nested <- discoverNested parentId p
                pure (topCand : nested)
  let gitTargets = [ (candId c, candPath c) | c <- topCandidates, candHasGit c ]
  gitMap <- collectGitParallel 8 gitTargets
  let nestedCounts = Map.fromListWith (+)
        [ (pid, 1 :: Int) | c <- topCandidates, Just pid <- [candParent c] ]
  -- Build top-level repos first so nested packages can inherit parent git/changelog info.
  let (topCands, nestedCands) = splitByNested topCandidates
  topInfos <- forM topCands $ \c -> do
    let hasChildren = Map.findWithDefault 0 (candId c) nestedCounts > 0
        gi          = Map.findWithDefault emptyGitInfo (candId c) gitMap
    inspectCandidate c hasChildren gi Nothing
  let topMap = Map.fromList [ (riId r, r) | r <- topInfos ]
  nestedInfos <- forM nestedCands $ \c -> do
    let mParent = candParent c >>= (`Map.lookup` topMap)
        gi      = case Map.lookup (candId c) gitMap of
                    Just ownGi -> ownGi
                    Nothing    -> maybe emptyGitInfo riGit mParent
        mParentCl = riChangelog <$> mParent
    inspectCandidate c False gi mParentCl
  pure (sortOn riId (topInfos ++ nestedInfos), cfg)

splitByNested :: [Candidate] -> ([Candidate], [Candidate])
splitByNested = foldr go ([], [])
  where
    go c (ts, ns)
      | candIsNested c = (ts, c : ns)
      | otherwise      = (c : ts, ns)

discoverNested :: RepoId -> FilePath -> IO [Candidate]
discoverNested parentId parentPath = do
  -- Skip compiler repositories when scanning for nested monorepo packages.
  isComp <- isCompilerLayout parentPath
  if isComp
    then pure []
    else do
      subs <- listDirSafe parentPath
      nestedDirs <- filterM (isNestedHPackage parentPath) (sort subs)
      forM nestedDirs $ \sub -> do
        let subPath = parentPath </> sub
        hasGit <- doesPathExistSafe (subPath </> ".git")
        pure Candidate
          { candId       = normalizeRepoId (parentId <> "/" <> T.pack sub)
          , candPath     = subPath
          , candParent   = Just parentId
          , candIsNested = True
          , candHasGit   = hasGit
          }

isNestedHPackage :: FilePath -> FilePath -> IO Bool
isNestedHPackage parentPath sub
  | isIgnoredNestedDir sub = pure False
  | otherwise = do
      let p = parentPath </> sub
      isDir <- doesDirectoryExistSafe p
      if not isDir
        then pure False
        else doesFileExistSafe (p </> "h.toml")

isCompilerLayout :: FilePath -> IO Bool
isCompilerLayout dir = do
  hasComp <- doesDirectoryExistSafe (dir </> "compiler")
  hasBoot <- doesDirectoryExistSafe (dir </> "bootstrap")
  pure (hasComp && hasBoot)

inspectCandidate
  :: Candidate
  -> Bool
  -> GitInfo
  -> Maybe ChangelogState
  -> IO RepoInfo
inspectCandidate cand hasChildren gi mParentChangelog = do
  let dir = candPath cand
  mManifestTxt <- readTextFileSafe (dir </> "h.toml")
  let mManifest = parseHManifest <$> mManifestTxt
  mMakeTxt <- readTextFileSafe (dir </> "Makefile")
  let hasMakefile = case mMakeTxt of
                      Just _  -> True
                      Nothing -> False
      hasMakeTest = maybe False hasMakeTestTarget mMakeTxt
  hasZig   <- doesFileExistSafe (dir </> "build.zig")
  hasTests <- doesDirectoryExistSafe (dir </> "tests")
  isComp   <- if candIsNested cand then pure False else isCompilerLayout dir
  let kind
        | isComp                      = KindHCompiler
        | hasChildren                 = KindHMonorepo
        | Just _ <- mManifest         = KindHPackage
        | hasZig                      = KindZig
        | hasMakefile                 = KindMake
        | otherwise                   = KindOther
      testPlan
        | hasMakeTest                 = RunMakeTest
        | Just _ <- mManifest
        , hasTests                    = RunHlcTest "tests/"
        | otherwise                   = SkipNoTestTarget
  mClTxt <- readTextFileSafe (dir </> "CHANGELOG.md")
  let clState = case mClTxt of
                  Just txt -> parseChangelog txt
                  Nothing  -> fromMaybe ChangelogMissing mParentChangelog
      drift   = computeChangelogDrift (candIsNested cand) gi clState
      baseNm  = case T.splitOn "/" (candId cand) of
                  [] -> candId cand
                  xs -> lastNonEmpty (candId cand) xs
      name    = fromMaybe baseNm (mManifest >>= mfName)
  pure RepoInfo
    { riId             = candId cand
    , riName           = name
    , riPath           = dir
    , riParentRepo     = candParent cand
    , riIsNested       = candIsNested cand
    , riKind           = kind
    , riManifest       = mManifest
    , riHasMakefile    = hasMakefile
    , riHasMakeTest    = hasMakeTest
    , riHasBuildZig    = hasZig
    , riHasTestsDir    = hasTests
    , riTestPlan       = testPlan
    , riChangelog      = clState
    , riChangelogDrift = drift
    , riGit            = gi
    }

lastNonEmpty :: Text -> [Text] -> Text
lastNonEmpty fallback []     = fallback
lastNonEmpty _        [x]    = x
lastNonEmpty fallback (_:xs) = lastNonEmpty fallback xs

-- | Collect Git telemetry across multiple repositories concurrently using an
-- STM work queue and bounded worker count.
collectGitParallel :: Int -> [(RepoId, FilePath)] -> IO (Map RepoId GitInfo)
collectGitParallel _ [] = pure Map.empty
collectGitParallel maxWorkers items = do
  let workerCount = max 1 (min maxWorkers (length items))
  queue      <- newTQueueIO
  resultsVar <- newTVarIO Map.empty
  activeVar  <- newTVarIO workerCount
  atomically $ forM_ items (writeTQueue queue)
  replicateM_ workerCount $
    forkIO $
      worker queue resultsVar
        `finally` atomically (modifyTVar' activeVar (subtract 1))
  atomically $ do
    active <- readTVar activeVar
    check (active == 0)
  readTVarIO resultsVar
  where
    worker :: TQueue (RepoId, FilePath) -> TVar (Map RepoId GitInfo) -> IO ()
    worker q resVar = do
      mJob <- atomically (tryReadTQueue q)
      case mJob of
        Nothing -> pure ()
        Just (rid, path) -> do
          gi <- collectGitInfo path
          atomically (modifyTVar' resVar (Map.insert rid gi))
          worker q resVar

isIgnoredTopEntry :: FilePath -> Bool
isIgnoredTopEntry []      = True
isIgnoredTopEntry ('.':_) = True
isIgnoredTopEntry _       = False

isIgnoredNestedDir :: FilePath -> Bool
isIgnoredNestedDir []      = True
isIgnoredNestedDir ('.':_) = True
isIgnoredNestedDir name = name `elem`
  [ "build"
  , "zig-out"
  , "zig-cache"
  , "target"
  , "node_modules"
  , "dist"
  , "bin"
  , "assets"
  , "docs"
  , "examples"
  , "tests"
  , "scripts"
  , "packaging"
  , "vendor"
  , "wiki"
  , "site"
  , "man"
  , "editors"
  ]

readTextFileSafe :: FilePath -> IO (Maybe Text)
readTextFileSafe path =
  (do
    exists <- doesFileExist path
    if not exists
      then pure Nothing
      else do
        bs <- BS.readFile path
        pure (Just (TE.decodeUtf8With TEE.lenientDecode bs))
  ) `catch` (\(_ :: IOException) -> pure Nothing)

listDirSafe :: FilePath -> IO [FilePath]
listDirSafe dir =
  listDirectory dir `catch` (\(_ :: IOException) -> pure [])

doesDirectoryExistSafe :: FilePath -> IO Bool
doesDirectoryExistSafe p =
  doesDirectoryExist p `catch` (\(_ :: IOException) -> pure False)

doesFileExistSafe :: FilePath -> IO Bool
doesFileExistSafe p =
  doesFileExist p `catch` (\(_ :: IOException) -> pure False)

doesPathExistSafe :: FilePath -> IO Bool
doesPathExistSafe p =
  doesPathExist p `catch` (\(_ :: IOException) -> pure False)
