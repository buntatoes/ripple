{-# LANGUAGE OverloadedStrings #-}

-- | Workspace scanner that discovers depth-1 repositories and depth-2 nested
-- packages across H, Rust, Go, Node, Python, Haskell, Zig, Make, and generic
-- Git ecosystems, parses manifests / @Makefile@ / @CHANGELOG.md@, and gathers
-- Git telemetry in parallel via an STM worker pool.
module Ripple.Discovery
  ( discoverWorkspace
  , readTextFileSafe
  ) where

import Control.Concurrent (forkIO)
import Control.Concurrent.STM
import Control.Exception (IOException, catch, finally)
import Control.Monad (filterM, forM, forM_, replicateM_)
import qualified Data.ByteString as BS
import Data.List (isSuffixOf, sort, sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust)
import Data.Set (Set)
import qualified Data.Set as Set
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
  ( hasCabalTestSuite
  , hasMakeTestTarget
  , hasPackageJsonTestScript
  , parseBuildZigZon
  , parseCabalFile
  , parseCargoToml
  , parseChangelog
  , parseGoMod
  , parseHManifest
  , parsePackageJson
  , parsePyprojectToml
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
  , candHasHtoml :: Bool
  } deriving (Eq, Show)

-- | Discover all repositories and nested packages under @rootDir@, plus
-- optional @.ripple.conf@ settings.
discoverWorkspace :: FilePath -> IO ([RepoInfo], WorkspaceConfig)
discoverWorkspace rootDir = do
  rootAbs <- canonicalizePath rootDir
  cfgTxt  <- readTextFileSafe (rootAbs </> ".ripple.conf")
  let cfg            = maybe defaultWorkspaceConfig parseWorkspaceConfig cfgTxt
      ignoreSet      = Set.fromList (map normalizeRepoId (wcIgnore cfg))
      scanNested     = fromMaybe True (wcNested cfg)
      checkChangelog = fromMaybe True (wcCheckChangelog cfg)
  entries <- listDirSafe rootAbs
  topCandidates <- fmap concat $ forM (sort entries) $ \name -> do
    let parentId = normalizeRepoId (T.pack name)
    if isIgnoredTopEntry ignoreSet name parentId
      then pure []
      else do
        let p = rootAbs </> name
        isDir <- doesDirectoryExistSafe p
        if not isDir
          then pure []
          else do
            hasGit      <- doesPathExistSafe (p </> ".git")
            hasHtoml    <- doesFileExistSafe (p </> "h.toml")
            hasManifest <- if hasHtoml then pure True else hasAnyManifest p
            if not (hasGit || hasManifest)
              then pure []
              else do
                let topCand = Candidate
                      { candId       = parentId
                      , candPath     = p
                      , candParent   = Nothing
                      , candIsNested = False
                      , candHasGit   = hasGit
                      , candHasHtoml = hasHtoml
                      }
                nested <- if scanNested
                            then discoverNested ignoreSet parentId p
                            else pure []
                pure (topCand : nested)
  let gitTargets = [ (candId c, candPath c) | c <- topCandidates, candHasGit c ]
  gitMap <- collectGitParallel 8 gitTargets
  let hNestedCounts = Map.fromListWith (+)
        [ (pid, 1 :: Int)
        | c <- topCandidates
        , Just pid <- [candParent c]
        , candHasHtoml c
        ]
  -- Build top-level repos first so nested packages can inherit parent git/changelog info.
  let (topCands, nestedCands) = splitByNested topCandidates
  topInfos <- forM topCands $ \c -> do
    let hasHChildren = Map.findWithDefault 0 (candId c) hNestedCounts > 0
        gi           = Map.findWithDefault emptyGitInfo (candId c) gitMap
    inspectCandidate checkChangelog c hasHChildren gi Nothing
  let topMap = Map.fromList [ (riId r, r) | r <- topInfos ]
  nestedInfos <- forM nestedCands $ \c -> do
    let mParent = candParent c >>= (`Map.lookup` topMap)
        gi      = case Map.lookup (candId c) gitMap of
                    Just ownGi -> ownGi
                    Nothing    -> maybe emptyGitInfo riGit mParent
        mParentCl = riChangelog <$> mParent
    inspectCandidate checkChangelog c False gi mParentCl
  pure (sortOn riId (topInfos ++ nestedInfos), cfg)

splitByNested :: [Candidate] -> ([Candidate], [Candidate])
splitByNested = foldr go ([], [])
  where
    go c (ts, ns)
      | candIsNested c = (ts, c : ns)
      | otherwise      = (c : ts, ns)

discoverNested :: Set Text -> RepoId -> FilePath -> IO [Candidate]
discoverNested ignoreSet parentId parentPath = do
  -- Skip compiler repositories when scanning for nested monorepo packages.
  isComp <- isCompilerLayout parentPath
  if isComp
    then pure []
    else do
      subs <- listDirSafe parentPath
      nestedDirs <- filterM (isNestedPackage ignoreSet parentId parentPath) (sort subs)
      forM nestedDirs $ \sub -> do
        let subPath = parentPath </> sub
        hasGit   <- doesPathExistSafe (subPath </> ".git")
        hasHtoml <- doesFileExistSafe (subPath </> "h.toml")
        pure Candidate
          { candId       = normalizeRepoId (parentId <> "/" <> T.pack sub)
          , candPath     = subPath
          , candParent   = Just parentId
          , candIsNested = True
          , candHasGit   = hasGit
          , candHasHtoml = hasHtoml
          }

isNestedPackage :: Set Text -> RepoId -> FilePath -> FilePath -> IO Bool
isNestedPackage ignoreSet parentId parentPath sub
  | isIgnoredNestedDir ignoreSet parentId sub = pure False
  | otherwise = do
      let p = parentPath </> sub
      isDir <- doesDirectoryExistSafe p
      if not isDir
        then pure False
        else hasAnyManifest p

hasAnyManifest :: FilePath -> IO Bool
hasAnyManifest dir = do
  h <- doesFileExistSafe (dir </> "h.toml")
  if h then pure True else do
    c <- doesFileExistSafe (dir </> "Cargo.toml")
    if c then pure True else do
      g <- doesFileExistSafe (dir </> "go.mod")
      if g then pure True else do
        n <- doesFileExistSafe (dir </> "package.json")
        if n then pure True else do
          p <- doesFileExistSafe (dir </> "pyproject.toml")
          if p then pure True else do
            z <- doesFileExistSafe (dir </> "build.zig")
            if z then pure True else isJust <$> findFirstCabalFile dir

findFirstCabalFile :: FilePath -> IO (Maybe FilePath)
findFirstCabalFile dir = do
  entries <- listDirSafe dir
  let cabalNames = sort (filter (isSuffixOf ".cabal") entries)
  matches <- filterM (\f -> doesFileExistSafe (dir </> f)) cabalNames
  case matches of
    (f : _) -> pure (Just f)
    []      -> pure Nothing

isCompilerLayout :: FilePath -> IO Bool
isCompilerLayout dir = do
  hasComp <- doesDirectoryExistSafe (dir </> "compiler")
  hasBoot <- doesDirectoryExistSafe (dir </> "bootstrap")
  pure (hasComp && hasBoot)

inspectCandidate
  :: Bool
  -> Candidate
  -> Bool
  -> GitInfo
  -> Maybe ChangelogState
  -> IO RepoInfo
inspectCandidate checkChangelog cand hasHChildren gi mParentChangelog = do
  let dir = candPath cand
  mHtomlTxt  <- readTextFileSafe (dir </> "h.toml")
  mCargoTxt  <- readTextFileSafe (dir </> "Cargo.toml")
  mGoModTxt  <- readTextFileSafe (dir </> "go.mod")
  mPkgTxt    <- readTextFileSafe (dir </> "package.json")
  mPyprojTxt <- readTextFileSafe (dir </> "pyproject.toml")
  mCabalFile <- findFirstCabalFile dir
  mCabalTxt  <- case mCabalFile of
                  Just f  -> readTextFileSafe (dir </> f)
                  Nothing -> pure Nothing
  hasZig     <- doesFileExistSafe (dir </> "build.zig")
  mZonTxt    <- if hasZig then readTextFileSafe (dir </> "build.zig.zon") else pure Nothing
  mMakeTxt   <- readTextFileSafe (dir </> "Makefile")
  let hasMakefile = isJust mMakeTxt
      hasMakeTest = maybe False hasMakeTestTarget mMakeTxt
  hasTests   <- doesDirectoryExistSafe (dir </> "tests")
  hasTestDir <- doesDirectoryExistSafe (dir </> "test")
  isComp     <- if candIsNested cand then pure False else isCompilerLayout dir
  let (kind, mManifestFile, mManifest)
        | isComp =
            ( KindHCompiler
            , Just "h.toml" <* mHtomlTxt
            , parseHManifest <$> mHtomlTxt
            )
        | hasHChildren =
            let (mfFile, mfParsed) = selectFirstManifest mHtomlTxt mCargoTxt mGoModTxt mPkgTxt mPyprojTxt mCabalFile mCabalTxt hasZig mZonTxt
            in (KindHMonorepo, mfFile, mfParsed)
        | Just t <- mHtomlTxt =
            (KindHPackage, Just "h.toml", Just (parseHManifest t))
        | Just t <- mCargoTxt =
            (KindRust, Just "Cargo.toml", Just (parseCargoToml t))
        | Just t <- mGoModTxt =
            (KindGo, Just "go.mod", Just (parseGoMod t))
        | Just t <- mPkgTxt =
            (KindNode, Just "package.json", Just (parsePackageJson t))
        | Just t <- mPyprojTxt =
            (KindPython, Just "pyproject.toml", Just (parsePyprojectToml t))
        | Just f <- mCabalFile, Just t <- mCabalTxt =
            (KindHaskell, Just f, Just (parseCabalFile t))
        | hasZig =
            ( KindZig
            , Just "build.zig.zon" <* mZonTxt
            , parseBuildZigZon <$> mZonTxt
            )
        | hasMakefile =
            (KindMake, Nothing, Nothing)
        | otherwise =
            (KindOther, Nothing, Nothing)
      testPlan
        | hasMakeTest = RunMakeTest
        | Just _ <- mHtomlTxt, hasTests = RunHlcTest "tests/"
        | Just _ <- mCargoTxt = RunCommand "cargo" ["test"]
        | Just _ <- mGoModTxt = RunCommand "go" ["test", "./..."]
        | Just t <- mPkgTxt, hasPackageJsonTestScript t = RunCommand "npm" ["test"]
        | Just _ <- mPyprojTxt, hasTests || hasTestDir = RunCommand "pytest" []
        | Just t <- mCabalTxt, hasCabalTestSuite t = RunCommand "cabal" ["test"]
        | hasZig = RunCommand "zig" ["build", "test"]
        | otherwise = SkipNoTestTarget
  mClTxt <- readTextFileSafe (dir </> "CHANGELOG.md")
  let clState = case mClTxt of
                  Just txt -> parseChangelog txt
                  Nothing  -> fromMaybe ChangelogMissing mParentChangelog
      drift   = if checkChangelog
                  then computeChangelogDrift (candIsNested cand) gi clState
                  else False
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
    , riManifestFile   = mManifestFile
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

selectFirstManifest
  :: Maybe Text
  -> Maybe Text
  -> Maybe Text
  -> Maybe Text
  -> Maybe Text
  -> Maybe FilePath
  -> Maybe Text
  -> Bool
  -> Maybe Text
  -> (Maybe FilePath, Maybe HManifest)
selectFirstManifest mHtoml mCargo mGoMod mPkg mPyproj mCabalFile mCabalTxt hasZig mZon
  | Just t <- mHtoml = (Just "h.toml", Just (parseHManifest t))
  | Just t <- mCargo = (Just "Cargo.toml", Just (parseCargoToml t))
  | Just t <- mGoMod = (Just "go.mod", Just (parseGoMod t))
  | Just t <- mPkg   = (Just "package.json", Just (parsePackageJson t))
  | Just t <- mPyproj = (Just "pyproject.toml", Just (parsePyprojectToml t))
  | Just f <- mCabalFile, Just t <- mCabalTxt = (Just f, Just (parseCabalFile t))
  | hasZig, Just t <- mZon = (Just "build.zig.zon", Just (parseBuildZigZon t))
  | otherwise = (Nothing, Nothing)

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

isIgnoredTopEntry :: Set Text -> FilePath -> RepoId -> Bool
isIgnoredTopEntry _ [] _ = True
isIgnoredTopEntry _ ('.':_) _ = True
isIgnoredTopEntry ignoreSet name rid =
  Set.member (normalizeRepoId (T.pack name)) ignoreSet || Set.member rid ignoreSet

isIgnoredNestedDir :: Set Text -> RepoId -> FilePath -> Bool
isIgnoredNestedDir _ _ [] = True
isIgnoredNestedDir _ _ ('.':_) = True
isIgnoredNestedDir ignoreSet parentId name =
  let normName = normalizeRepoId (T.pack name)
      nestedId = normalizeRepoId (parentId <> "/" <> normName)
  in Set.member normName ignoreSet
       || Set.member nestedId ignoreSet
       || name `elem`
            [ "build"
            , "zig-out"
            , "zig-cache"
            , "target"
            , "node_modules"
            , "dist"
            , "dist-newstyle"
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
            , "__pycache__"
            , ".venv"
            , "venv"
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
