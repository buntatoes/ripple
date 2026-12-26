{-# LANGUAGE OverloadedStrings #-}

-- | Core domain types for multi-repository workspace inspection, dependency
-- graphing, parallel execution, and diagnostics.
module Ripple.Types
  ( RepoId
  , RepoKind (..)
  , repoKindLabel
  , isHKind
  , DepKind (..)
  , ManifestDep (..)
  , HManifest (..)
  , emptyManifest
  , ChangelogState (..)
  , DirtyCounts (..)
  , emptyDirtyCounts
  , isDirty
  , totalDirty
  , GitInfo (..)
  , emptyGitInfo
  , TestPlan (..)
  , RepoInfo (..)
  , WorkspaceConfig (..)
  , defaultWorkspaceConfig
  , EdgeReason (..)
  , DepGraph (..)
  , TopoResult (..)
  , RunStatus (..)
  , isRunFailure
  , RepoRunResult (..)
  , RunnerOpts (..)
  , defaultRunnerOpts
  , IssueSeverity (..)
  , DoctorIssue (..)
  , ToolCheck (..)
  , isNonMainBranch
  , computeChangelogDrift
  ) where

import Data.Map.Strict (Map)
import Data.Set (Set)
import Data.Text (Text)

-- | Unique repository or nested package identifier relative to the workspace
-- root, normalized with forward slashes (for example @\"coupe\"@ or
-- @\"hllibs/hlwin\"@).
type RepoId = Text

data RepoKind
  = KindHCompiler -- ^ H compiler repository containing @compiler/@ and @bootstrap/@.
  | KindHMonorepo -- ^ Git repository containing nested H packages.
  | KindHPackage  -- ^ H package with an @h.toml@ manifest.
  | KindZig       -- ^ Zig project containing @build.zig@.
  | KindMake      -- ^ Project containing a @Makefile@.
  | KindOther     -- ^ Generic Git repository.
  deriving (Eq, Ord, Show)

repoKindLabel :: RepoKind -> Text
repoKindLabel KindHCompiler = "h-compiler"
repoKindLabel KindHMonorepo = "h-mono"
repoKindLabel KindHPackage  = "h-pkg"
repoKindLabel KindZig       = "zig"
repoKindLabel KindMake      = "make"
repoKindLabel KindOther     = "git"

isHKind :: RepoKind -> Bool
isHKind KindHCompiler = True
isHKind KindHMonorepo = True
isHKind KindHPackage  = True
isHKind _             = False

data DepKind
  = DepLocalPath FilePath
  | DepGitHub Text (Maybe Text) (Maybe FilePath)
  | DepOther Text
  deriving (Eq, Ord, Show)

data ManifestDep = ManifestDep
  { depName  :: Text
  , depKind  :: DepKind
  , depIsDev :: Bool
  } deriving (Eq, Ord, Show)

data HManifest = HManifest
  { mfName    :: Maybe Text
  , mfVersion :: Maybe Text
  , mfLicense :: Maybe Text
  , mfEntry   :: Maybe FilePath
  , mfDeps    :: [ManifestDep]
  } deriving (Eq, Ord, Show)

emptyManifest :: HManifest
emptyManifest = HManifest
  { mfName    = Nothing
  , mfVersion = Nothing
  , mfLicense = Nothing
  , mfEntry   = Nothing
  , mfDeps    = []
  }

data ChangelogState
  = ChangelogMissing
  | ChangelogNoUnreleased
  | ChangelogUnreleasedEmpty
  | ChangelogUnreleasedOk Int
  deriving (Eq, Ord, Show)

data DirtyCounts = DirtyCounts
  { dcStaged    :: Int
  , dcUnstaged  :: Int
  , dcUntracked :: Int
  } deriving (Eq, Ord, Show)

emptyDirtyCounts :: DirtyCounts
emptyDirtyCounts = DirtyCounts 0 0 0

isDirty :: DirtyCounts -> Bool
isDirty dc = totalDirty dc > 0

totalDirty :: DirtyCounts -> Int
totalDirty dc = dcStaged dc + dcUnstaged dc + dcUntracked dc

data GitInfo = GitInfo
  { giBranch          :: Text
  , giDetached        :: Bool
  , giHeadShort       :: Maybe Text
  , giDirty           :: DirtyCounts
  , giAhead           :: Maybe Int
  , giBehind          :: Maybe Int
  , giLatestTag       :: Maybe Text
  , giCommitsSinceTag :: Maybe Int
  , giLastCommitRel   :: Maybe Text
  , giLastCommitEpoch :: Maybe Int
  , giIsGitRepo       :: Bool
  } deriving (Eq, Ord, Show)

emptyGitInfo :: GitInfo
emptyGitInfo = GitInfo
  { giBranch          = "-"
  , giDetached        = False
  , giHeadShort       = Nothing
  , giDirty           = emptyDirtyCounts
  , giAhead           = Nothing
  , giBehind          = Nothing
  , giLatestTag       = Nothing
  , giCommitsSinceTag = Nothing
  , giLastCommitRel   = Nothing
  , giLastCommitEpoch = Nothing
  , giIsGitRepo       = False
  }

data TestPlan
  = RunMakeTest
  | RunHlcTest FilePath
  | SkipNoTestTarget
  deriving (Eq, Ord, Show)

data RepoInfo = RepoInfo
  { riId             :: RepoId
  , riName           :: Text
  , riPath           :: FilePath
  , riParentRepo     :: Maybe RepoId
  , riIsNested       :: Bool
  , riKind           :: RepoKind
  , riManifest       :: Maybe HManifest
  , riHasMakefile    :: Bool
  , riHasMakeTest    :: Bool
  , riHasBuildZig    :: Bool
  , riHasTestsDir    :: Bool
  , riTestPlan       :: TestPlan
  , riChangelog      :: ChangelogState
  , riChangelogDrift :: Bool
  , riGit            :: GitInfo
  } deriving (Eq, Ord, Show)

data WorkspaceConfig = WorkspaceConfig
  { wcJobs            :: Maybe Int
  , wcTimeout         :: Maybe Int
  , wcSkip            :: [RepoId]
  , wcIncludeCompiler :: Maybe Bool
  } deriving (Eq, Ord, Show)

defaultWorkspaceConfig :: WorkspaceConfig
defaultWorkspaceConfig = WorkspaceConfig
  { wcJobs            = Nothing
  , wcTimeout         = Nothing
  , wcSkip            = []
  , wcIncludeCompiler = Nothing
  }

data EdgeReason
  = EdgeCompilerToolchain
  | EdgeManifestPath
  | EdgeManifestGitHub
  | EdgeMonorepoMember
  deriving (Eq, Ord, Show)

data DepGraph = DepGraph
  { dgNodes      :: Map RepoId RepoInfo
  , dgDeps       :: Map RepoId (Set RepoId)
  , dgDependents :: Map RepoId (Set RepoId)
  , dgEdgeReason :: Map (RepoId, RepoId) EdgeReason
  } deriving (Eq, Show)

data TopoResult
  = TopoOk [[RepoId]]
  | TopoCycle [RepoId]
  deriving (Eq, Show)

data RunStatus
  = StatusPass
  | StatusFail Int
  | StatusTimeout
  | StatusSkipped Text
  | StatusDryRun
  deriving (Eq, Ord, Show)

isRunFailure :: RunStatus -> Bool
isRunFailure (StatusFail _) = True
isRunFailure StatusTimeout  = True
isRunFailure _              = False

data RepoRunResult = RepoRunResult
  { rrRepoId      :: RepoId
  , rrWave        :: Int
  , rrStatus      :: RunStatus
  , rrCommand     :: Text
  , rrDurationSec :: Double
  , rrOutput      :: Text
  , rrLogPath     :: Maybe FilePath
  } deriving (Eq, Show)

data RunnerOpts = RunnerOpts
  { roJobs       :: Int
  , roTimeoutSec :: Int
  , roFailFast   :: Bool
  , roDryRun     :: Bool
  , roKeepLogs   :: Maybe FilePath
  } deriving (Eq, Show)

defaultRunnerOpts :: RunnerOpts
defaultRunnerOpts = RunnerOpts
  { roJobs       = 4
  , roTimeoutSec = 120
  , roFailFast   = False
  , roDryRun     = False
  , roKeepLogs   = Nothing
  }

data IssueSeverity
  = SevError
  | SevWarn
  deriving (Eq, Ord, Show)

data DoctorIssue = DoctorIssue
  { diSeverity :: IssueSeverity
  , diRepoId   :: Maybe RepoId
  , diCode     :: Text
  , diMessage  :: Text
  } deriving (Eq, Ord, Show)

data ToolCheck = ToolCheck
  { tcName    :: Text
  , tcPath    :: Maybe FilePath
  , tcVersion :: Maybe Text
  } deriving (Eq, Ord, Show)

isNonMainBranch :: Text -> Bool
isNonMainBranch b = b `notElem` ["main", "master", "-", "(initial)", ""]

-- | Flag changelog drift on top-level Git repositories when a non-main branch
-- has uncommitted changes or commits past its latest tag without populated
-- entries under @## [Unreleased]@.
computeChangelogDrift :: Bool -> GitInfo -> ChangelogState -> Bool
computeChangelogDrift isNested gi cl
  | isNested || not (giIsGitRepo gi) = False
  | ChangelogUnreleasedOk _ <- cl    = False
  | otherwise =
      let nonMain         = isNonMainBranch (giBranch gi)
          dirty           = isDirty (giDirty gi)
          untaggedCommits = maybe False (> 0) (giCommitsSinceTag gi)
      in nonMain && (dirty || untaggedCommits)
