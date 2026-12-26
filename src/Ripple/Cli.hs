{-# LANGUAGE OverloadedStrings #-}

-- | Command-line parser and command dispatcher for @ripple@.
module Ripple.Cli
  ( runCli
  , rippleVersion
  ) where

import Control.Exception (IOException, catch)
import Control.Monad (unless)
import Data.List (sort)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import GHC.Clock (getMonotonicTimeNSec)
import System.Directory (canonicalizePath, doesDirectoryExist, findExecutable)
import System.Environment (getArgs, lookupEnv)
import System.Exit (ExitCode (..), exitWith)
import System.IO (hFlush, stderr, stdout)
import System.Process (readProcessWithExitCode)
import Text.Read (readMaybe)

import Ripple.Discovery (discoverWorkspace)
import Ripple.Graph
  ( auditWorkspace
  , buildDepGraph
  , downstreamOf
  , renderDot
  , resolveRepoSelector
  , topoWaves
  )
import Ripple.Platform (detectColorSupport, resolveMakeCommand, splitLines)
import Ripple.Render
  ( renderDoctorJson
  , renderDoctorReport
  , renderGraphCycle
  , renderGraphJson
  , renderGraphWaves
  , renderProgressLine
  , renderStatusJson
  , renderStatusTable
  , renderTestJson
  , renderTestSummary
  )
import Ripple.Runner (runTestWaves)
import Ripple.Tests (runSelfTests)
import Ripple.Types

rippleVersion :: Text
rippleVersion = "0.1.0"

data Command
  = CmdStatus StatusOpts
  | CmdGraph GraphOpts
  | CmdTest TestOpts
  | CmdDoctor DoctorOpts
  | CmdSelfTest
  | CmdHelp
  | CmdVersion
  deriving (Eq, Show)

data StatusOpts = StatusOpts
  { soRoot      :: Maybe FilePath
  , soHOnly     :: Bool
  , soDirtyOnly :: Bool
  , soNested    :: Bool
  , soJson      :: Bool
  , soNoColor   :: Bool
  } deriving (Eq, Show)

data GraphOpts = GraphOpts
  { goRoot            :: Maybe FilePath
  , goDownstream      :: Maybe Text
  , goIncludeCompiler :: Bool
  , goHOnly           :: Bool
  , goDot             :: Bool
  , goJson            :: Bool
  , goNoColor         :: Bool
  } deriving (Eq, Show)

data TestOpts = TestOpts
  { toRoot            :: Maybe FilePath
  , toDownstream      :: Maybe Text
  , toIncludeCompiler :: Maybe Bool
  , toHOnly           :: Bool
  , toDirtyOnly       :: Bool
  , toOnly            :: [Text]
  , toSkip            :: [Text]
  , toJobs            :: Maybe Int
  , toTimeout         :: Maybe Int
  , toDryRun          :: Bool
  , toFailFast        :: Bool
  , toKeepLogs        :: Maybe FilePath
  , toJson            :: Bool
  , toNoColor         :: Bool
  } deriving (Eq, Show)

data DoctorOpts = DoctorOpts
  { doRoot    :: Maybe FilePath
  , doJson    :: Bool
  , doNoColor :: Bool
  } deriving (Eq, Show)

runCli :: IO ()
runCli = do
  args <- getArgs
  case parseArgs args of
    Left err -> do
      TIO.hPutStrLn stderr ("ripple: " <> err)
      TIO.hPutStrLn stderr "Run 'ripple --help' for usage."
      exitWith (ExitFailure 2)
    Right cmd -> dispatch cmd

dispatch :: Command -> IO ()
dispatch CmdHelp = TIO.putStr usageText
dispatch CmdVersion = TIO.putStrLn ("ripple " <> rippleVersion)
dispatch CmdSelfTest = do
  ok <- runSelfTests
  if ok then pure () else exitWith (ExitFailure 1)
dispatch (CmdStatus opts) = runStatus opts
dispatch (CmdGraph opts)  = runGraph opts
dispatch (CmdTest opts)   = runTest opts
dispatch (CmdDoctor opts) = runDoctor opts

-- ---------------------------------------------------------------------------
-- Subcommand implementations
-- ---------------------------------------------------------------------------

resolveRoot :: Maybe FilePath -> IO FilePath
resolveRoot mArg = do
  raw <- case mArg of
           Just d  -> pure d
           Nothing -> do
             mEnv <- lookupEnv "RIPPLE_ROOT"
             case mEnv of
               Just e | not (null e) -> pure e
               _                     -> pure "."
  exists <- doesDirectoryExist raw
  unless exists $ do
    TIO.hPutStrLn stderr ("ripple: workspace root does not exist: " <> T.pack raw)
    exitWith (ExitFailure 2)
  canonicalizePath raw

resolveColor :: Bool -> IO Bool
resolveColor = detectColorSupport

runStatus :: StatusOpts -> IO ()
runStatus opts = do
  root <- resolveRoot (soRoot opts)
  useColor <- resolveColor (soNoColor opts)
  (allRepos, _cfg) <- discoverWorkspace root
  let nestedCount = length (filter riIsNested allRepos)
      baseRepos   = if soNested opts then allRepos else filter (not . riIsNested) allRepos
      filtered    = filter (matchStatus opts) baseRepos
      hiddenNested = if soNested opts then 0 else nestedCount
  if soJson opts
    then TIO.putStrLn (renderStatusJson root filtered)
    else TIO.putStr (renderStatusTable useColor root filtered hiddenNested)
  where
    matchStatus :: StatusOpts -> RepoInfo -> Bool
    matchStatus o r =
      (not (soHOnly o) || isHKind (riKind r))
        && (not (soDirtyOnly o) || isDirty (giDirty (riGit r)))

runGraph :: GraphOpts -> IO ()
runGraph opts = do
  root <- resolveRoot (goRoot opts)
  useColor <- resolveColor (goNoColor opts)
  (allRepos, cfg) <- discoverWorkspace root
  let byId = Map.fromList [ (riId r, r) | r <- allRepos ]
  mFocus <- case goDownstream opts of
    Nothing  -> pure Nothing
    Just sel ->
      case resolveRepoSelector allRepos sel of
        Left err  -> dieWith 2 err
        Right rid -> pure (Just rid)
  let focusIsCompiler = case mFocus >>= (`Map.lookup` byId) of
                          Just r  -> riKind r == KindHCompiler
                          Nothing -> False
      includeComp = goIncludeCompiler opts
                 || fromMaybe False (wcIncludeCompiler cfg)
                 || focusIsCompiler
      graph = buildDepGraph includeComp allRepos
      baseSet = case mFocus of
                  Just rid -> downstreamOf graph rid
                  Nothing  -> Map.keysSet (dgNodes graph)
      activeSet =
        if goHOnly opts
          then Set.filter (\rid -> maybe False (isHKind . riKind) (Map.lookup rid byId)) baseSet
          else baseSet
      dotSet = case mFocus of
                 Just rid -> Set.insert rid activeSet
                 Nothing  -> activeSet
      topo = topoWaves graph activeSet
  if goDot opts
    then TIO.putStr (renderDot graph dotSet mFocus)
    else if goJson opts
      then do
        TIO.putStrLn (renderGraphJson root mFocus graph topo)
        case topo of
          TopoCycle _ -> exitWith (ExitFailure 1)
          TopoOk _    -> pure ()
      else case topo of
        TopoCycle cyc -> do
          TIO.hPutStr stderr (renderGraphCycle useColor cyc)
          exitWith (ExitFailure 1)
        TopoOk ws -> TIO.putStr (renderGraphWaves useColor mFocus graph ws)

runTest :: TestOpts -> IO ()
runTest opts = do
  root <- resolveRoot (toRoot opts)
  useColor <- resolveColor (toNoColor opts)
  (allRepos, cfg) <- discoverWorkspace root
  let byId = Map.fromList [ (riId r, r) | r <- allRepos ]
  mFocus <- case toDownstream opts of
    Nothing  -> pure Nothing
    Just sel ->
      case resolveRepoSelector allRepos sel of
        Left err  -> dieWith 2 err
        Right rid -> pure (Just rid)
  onlyIds <- resolveSelectors allRepos (toOnly opts)
  skipCliIds <- resolveSelectors allRepos (toSkip opts)
  let cfgSkipIds = Set.fromList
        [ rid | tok <- wcSkip cfg, Right rid <- [resolveRepoSelector allRepos tok] ]
      onlySet = Set.fromList onlyIds
      skipSet = Set.difference (Set.union (Set.fromList skipCliIds) cfgSkipIds) onlySet
      focusIsCompiler = case mFocus >>= (`Map.lookup` byId) of
                          Just r  -> riKind r == KindHCompiler
                          Nothing -> False
      explicitComp = fromMaybe (fromMaybe False (wcIncludeCompiler cfg)) (toIncludeCompiler opts)
      graphComp    = explicitComp || focusIsCompiler
      graph        = buildDepGraph graphComp allRepos
      baseSet = case mFocus of
                  Just rid ->
                    let ds = downstreamOf graph rid
                    in if focusIsCompiler && explicitComp then Set.insert rid ds else ds
                  Nothing -> Map.keysSet (dgNodes graph)
      afterOnly = if Set.null onlySet then baseSet else Set.intersection baseSet onlySet
      afterFilters = Set.filter (matchTestFilters opts byId) afterOnly
      selectedSet  = Set.difference afterFilters skipSet
  case topoWaves graph selectedSet of
    TopoCycle cyc -> do
      if toJson opts
        then TIO.putStrLn (renderGraphJson root mFocus graph (TopoCycle cyc))
        else TIO.hPutStr stderr (renderGraphCycle useColor cyc)
      exitWith (ExitFailure 1)
    TopoOk waves -> do
      let preSkip = buildPreSkipMap byId selectedSet onlySet explicitComp
          rOpts = RunnerOpts
            { roJobs       = fromMaybe (fromMaybe (roJobs defaultRunnerOpts) (wcJobs cfg)) (toJobs opts)
            , roTimeoutSec = fromMaybe (fromMaybe (roTimeoutSec defaultRunnerOpts) (wcTimeout cfg)) (toTimeout opts)
            , roFailFast   = toFailFast opts
            , roDryRun     = toDryRun opts
            , roKeepLogs   = toKeepLogs opts
            }
          onResult res =
            unless (toJson opts) $
              (TIO.putStrLn (renderProgressLine useColor res) >> hFlush stdout)
                `catch` (\(_ :: IOException) -> pure ())
      t0 <- getMonotonicTimeNSec
      results <- runTestWaves rOpts graph waves preSkip onResult
      t1 <- getMonotonicTimeNSec
      let elapsed = fromIntegral (t1 - t0) / (1.0e9 :: Double)
      if toJson opts
        then TIO.putStrLn (renderTestJson root rOpts elapsed waves results)
        else TIO.putStr (renderTestSummary useColor rOpts elapsed results)
      whenAnyFailure results
  where
    matchTestFilters :: TestOpts -> Map.Map RepoId RepoInfo -> RepoId -> Bool
    matchTestFilters o byId rid =
      case Map.lookup rid byId of
        Nothing -> False
        Just r  ->
          (not (toHOnly o) || isHKind (riKind r))
            && (not (toDirtyOnly o) || isDirty (giDirty (riGit r)))

    whenAnyFailure :: [RepoRunResult] -> IO ()
    whenAnyFailure rs =
      if any (isRunFailure . rrStatus) rs
        then exitWith (ExitFailure 1)
        else pure ()

-- | Build skip reasons for compiler root repositories (when @--include-compiler@
-- is not set) and monorepo wrappers whose nested packages are already scheduled
-- in the active run set.
buildPreSkipMap
  :: Map.Map RepoId RepoInfo
  -> Set RepoId
  -> Set RepoId
  -> Bool
  -> Map.Map RepoId Text
buildPreSkipMap byId selectedSet onlySet includeComp =
  Map.fromList (concatMap check (sort (Set.toList selectedSet)))
  where
    hasSelectedChild :: RepoId -> Bool
    hasSelectedChild pid =
      any (\rid -> case Map.lookup rid byId of
                     Just r  -> riParentRepo r == Just pid
                     Nothing -> False)
          (Set.toList selectedSet)

    check :: RepoId -> [(RepoId, Text)]
    check rid
      | Set.member rid onlySet = []
      | otherwise =
          case Map.lookup rid byId of
            Just r
              | riKind r == KindHCompiler && not includeComp ->
                  [(rid, "compiler root (pass --include-compiler)")]
              | riKind r == KindHMonorepo && hasSelectedChild rid ->
                  [(rid, "covered by nested packages")]
            _ -> []

resolveSelectors :: [RepoInfo] -> [Text] -> IO [RepoId]
resolveSelectors repos sels = mapM go sels
  where
    go s = case resolveRepoSelector repos s of
             Left err  -> dieWith 2 err
             Right rid -> pure rid

runDoctor :: DoctorOpts -> IO ()
runDoctor opts = do
  root <- resolveRoot (doRoot opts)
  useColor <- resolveColor (doNoColor opts)
  makeExe <- resolveMakeCommand
  tools <- mapM checkTool ["hlc", "hlpkg", "git", T.pack makeExe]
  (repos, _cfg) <- discoverWorkspace root
  issues <- auditWorkspace repos
  if doJson opts
    then TIO.putStrLn (renderDoctorJson root tools issues)
    else TIO.putStr (renderDoctorReport useColor root tools issues)
  let hasErrors = any (\i -> diSeverity i == SevError) issues
  if hasErrors then exitWith (ExitFailure 1) else pure ()

checkTool :: Text -> IO ToolCheck
checkTool name = do
  mPath <- findExecutable (T.unpack name)
  case mPath of
    Nothing -> pure ToolCheck { tcName = name, tcPath = Nothing, tcVersion = Nothing }
    Just p -> do
      mVer <- probeVersion p
      pure ToolCheck { tcName = name, tcPath = Just p, tcVersion = mVer }
  where
    probeVersion :: FilePath -> IO (Maybe Text)
    probeVersion exe =
      (do
        (code, out, err) <- readProcessWithExitCode exe ["--version"] ""
        let raw = if null out then err else out
            firstLine = case filter (not . T.null) (map T.strip (splitLines (T.pack raw))) of
                          (l:_) -> Just l
                          []    -> Nothing
        case code of
          ExitSuccess -> pure firstLine
          ExitFailure _ -> pure firstLine
      ) `catch` (\(_ :: IOException) -> pure Nothing)

dieWith :: Int -> Text -> IO a
dieWith code msg = do
  TIO.hPutStrLn stderr ("ripple: " <> msg)
  exitWith (ExitFailure code)

-- ---------------------------------------------------------------------------
-- CLI argument parsing
-- ---------------------------------------------------------------------------

parseArgs :: [String] -> Either Text Command
parseArgs [] = Right CmdHelp
parseArgs (cmd : rest) =
  case cmd of
    "-h"        -> Right CmdHelp
    "--help"    -> Right CmdHelp
    "help"      -> Right CmdHelp
    "-V"        -> Right CmdVersion
    "--version" -> Right CmdVersion
    "self-test" -> if null rest then Right CmdSelfTest else Left "self-test takes no arguments"
    "status"    -> CmdStatus <$> parseStatusOpts defaultStatusOpts (expandEqFlags rest)
    "graph"     -> CmdGraph  <$> parseGraphOpts  defaultGraphOpts  (expandEqFlags rest)
    "test"      -> CmdTest   <$> parseTestOpts   defaultTestOpts   (expandEqFlags rest)
    "doctor"    -> CmdDoctor <$> parseDoctorOpts defaultDoctorOpts (expandEqFlags rest)
    other       -> Left ("unknown command '" <> T.pack other <> "'")

expandEqFlags :: [String] -> [String]
expandEqFlags = concatMap splitEq
  where
    splitEq :: String -> [String]
    splitEq s@('-':'-':_) =
      case break (== '=') s of
        (k, '=':v) -> [k, v]
        _          -> [s]
    splitEq s = [s]

defaultStatusOpts :: StatusOpts
defaultStatusOpts = StatusOpts Nothing False False False False False

defaultGraphOpts :: GraphOpts
defaultGraphOpts = GraphOpts Nothing Nothing False False False False False

defaultTestOpts :: TestOpts
defaultTestOpts = TestOpts Nothing Nothing Nothing False False [] [] Nothing Nothing False False Nothing False False

defaultDoctorOpts :: DoctorOpts
defaultDoctorOpts = DoctorOpts Nothing False False

parseStatusOpts :: StatusOpts -> [String] -> Either Text StatusOpts
parseStatusOpts o [] = Right o
parseStatusOpts o ("--root" : dir : xs) = parseStatusOpts (o { soRoot = Just dir }) xs
parseStatusOpts _ ["--root"]            = Left "--root requires a directory argument"
parseStatusOpts o ("--h-only" : xs)     = parseStatusOpts (o { soHOnly = True }) xs
parseStatusOpts o ("--dirty-only" : xs) = parseStatusOpts (o { soDirtyOnly = True }) xs
parseStatusOpts o ("--nested" : xs)     = parseStatusOpts (o { soNested = True }) xs
parseStatusOpts o ("--json" : xs)       = parseStatusOpts (o { soJson = True }) xs
parseStatusOpts o ("--no-color" : xs)   = parseStatusOpts (o { soNoColor = True }) xs
parseStatusOpts _ (bad : _)             = Left ("unknown option for status: " <> T.pack bad)

parseGraphOpts :: GraphOpts -> [String] -> Either Text GraphOpts
parseGraphOpts o [] = Right o
parseGraphOpts o ("--root" : dir : xs)         = parseGraphOpts (o { goRoot = Just dir }) xs
parseGraphOpts _ ["--root"]                    = Left "--root requires a directory argument"
parseGraphOpts o ("--downstream" : nm : xs)    = parseGraphOpts (o { goDownstream = Just (T.pack nm) }) xs
parseGraphOpts _ ["--downstream"]              = Left "--downstream requires a repository name"
parseGraphOpts o ("--include-compiler" : xs)   = parseGraphOpts (o { goIncludeCompiler = True }) xs
parseGraphOpts o ("--h-only" : xs)             = parseGraphOpts (o { goHOnly = True }) xs
parseGraphOpts o ("--dot" : xs)                = parseGraphOpts (o { goDot = True }) xs
parseGraphOpts o ("--json" : xs)               = parseGraphOpts (o { goJson = True }) xs
parseGraphOpts o ("--no-color" : xs)           = parseGraphOpts (o { goNoColor = True }) xs
parseGraphOpts _ (bad : _)                     = Left ("unknown option for graph: " <> T.pack bad)

parseTestOpts :: TestOpts -> [String] -> Either Text TestOpts
parseTestOpts o [] = Right o
parseTestOpts o ("--root" : dir : xs)         = parseTestOpts (o { toRoot = Just dir }) xs
parseTestOpts _ ["--root"]                    = Left "--root requires a directory argument"
parseTestOpts o ("--downstream" : nm : xs)    = parseTestOpts (o { toDownstream = Just (T.pack nm) }) xs
parseTestOpts _ ["--downstream"]              = Left "--downstream requires a repository name"
parseTestOpts o ("--include-compiler" : xs)   = parseTestOpts (o { toIncludeCompiler = Just True }) xs
parseTestOpts o ("--h-only" : xs)             = parseTestOpts (o { toHOnly = True }) xs
parseTestOpts o ("--dirty-only" : xs)         = parseTestOpts (o { toDirtyOnly = True }) xs
parseTestOpts o ("--only" : csv : xs)         = parseTestOpts (o { toOnly = toOnly o ++ splitCsv csv }) xs
parseTestOpts _ ["--only"]                    = Left "--only requires a comma-separated list"
parseTestOpts o ("--skip" : csv : xs)         = parseTestOpts (o { toSkip = toSkip o ++ splitCsv csv }) xs
parseTestOpts _ ["--skip"]                    = Left "--skip requires a comma-separated list"
parseTestOpts o ("--jobs" : n : xs)           = parsePositiveInt "--jobs" n >>= \v -> parseTestOpts (o { toJobs = Just v }) xs
parseTestOpts _ ["--jobs"]                    = Left "--jobs requires a positive integer"
parseTestOpts o ("-j" : n : xs)               = parsePositiveInt "-j" n >>= \v -> parseTestOpts (o { toJobs = Just v }) xs
parseTestOpts _ ["-j"]                        = Left "-j requires a positive integer"
parseTestOpts o ("--timeout" : n : xs)        = parsePositiveInt "--timeout" n >>= \v -> parseTestOpts (o { toTimeout = Just v }) xs
parseTestOpts _ ["--timeout"]                 = Left "--timeout requires a positive integer"
parseTestOpts o ("--dry-run" : xs)            = parseTestOpts (o { toDryRun = True }) xs
parseTestOpts o ("--fail-fast" : xs)          = parseTestOpts (o { toFailFast = True }) xs
parseTestOpts o ("--keep-logs" : dir : xs)    = parseTestOpts (o { toKeepLogs = Just dir }) xs
parseTestOpts _ ["--keep-logs"]               = Left "--keep-logs requires a directory path"
parseTestOpts o ("--json" : xs)               = parseTestOpts (o { toJson = True }) xs
parseTestOpts o ("--no-color" : xs)           = parseTestOpts (o { toNoColor = True }) xs
parseTestOpts _ (bad : _)                     = Left ("unknown option for test: " <> T.pack bad)

parseDoctorOpts :: DoctorOpts -> [String] -> Either Text DoctorOpts
parseDoctorOpts o [] = Right o
parseDoctorOpts o ("--root" : dir : xs) = parseDoctorOpts (o { doRoot = Just dir }) xs
parseDoctorOpts _ ["--root"]            = Left "--root requires a directory argument"
parseDoctorOpts o ("--json" : xs)       = parseDoctorOpts (o { doJson = True }) xs
parseDoctorOpts o ("--no-color" : xs)   = parseDoctorOpts (o { doNoColor = True }) xs
parseDoctorOpts _ (bad : _)             = Left ("unknown option for doctor: " <> T.pack bad)

parsePositiveInt :: Text -> String -> Either Text Int
parsePositiveInt flag raw =
  case readMaybe raw of
    Just n | n > 0 -> Right n
    _              -> Left (flag <> " expects a positive integer, got '" <> T.pack raw <> "'")

splitCsv :: String -> [Text]
splitCsv s =
  [ t | chunk <- T.splitOn "," (T.pack s)
      , let t = T.strip chunk
      , not (T.null t)
  ]

usageText :: Text
usageText = T.unlines
  [ "ripple " <> rippleVersion <> " - Multi-repo status matrix and topological H ripple-test runner"
  , ""
  , "Usage:"
  , "  ripple status [OPTIONS]     Show workspace Git and changelog status matrix"
  , "  ripple graph  [OPTIONS]     Show dependency graph, topological waves, or DOT"
  , "  ripple test   [OPTIONS]     Run tests in topological waves across repositories"
  , "  ripple doctor [OPTIONS]     Check toolchain binaries and workspace hygiene"
  , "  ripple self-test            Run built-in unit and integration test suite"
  , "  ripple --version            Print version"
  , "  ripple --help               Show this help"
  , ""
  , "Common options:"
  , "  --root DIR                  Workspace root (default: $RIPPLE_ROOT or '.')"
  , "  --json                      Emit structured JSON output"
  , "  --no-color                  Disable ANSI color output"
  , ""
  , "status options:"
  , "  --h-only                    Show only H compiler, monorepo, and package repos"
  , "  --dirty-only                Show only repositories with uncommitted changes"
  , "  --nested                    Include depth-2 nested H packages in table"
  , ""
  , "graph options:"
  , "  --downstream NAME           Show transitive dependents of NAME"
  , "  --include-compiler          Wire H compiler repo as implicit toolchain root"
  , "  --h-only                    Restrict graph view to H repositories"
  , "  --dot                       Output Graphviz DOT graph"
  , ""
  , "test options:"
  , "  --downstream NAME           Test transitive dependents of NAME"
  , "  --include-compiler          Include H compiler repo as Wave 0 root"
  , "  --h-only                    Test only H repositories"
  , "  --dirty-only                Test only dirty repositories"
  , "  --only LIST                 Comma-separated repository IDs or names to run"
  , "  --skip LIST                 Comma-separated repository IDs or names to skip"
  , "  --jobs N, -j N              Parallel worker count per wave (default: 4)"
  , "  --timeout SECS              Per-repository timeout in seconds (default: 120)"
  , "  --dry-run                   Print planned waves and commands without running"
  , "  --fail-fast                 Stop scheduling remaining work after first failure"
  , "  --keep-logs DIR             Write full output logs for failed/timed-out repos"
  ]
