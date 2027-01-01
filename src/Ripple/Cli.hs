{-# LANGUAGE OverloadedStrings #-}

-- | Command-line parser and command dispatcher for @ripple@.
module Ripple.Cli
  ( runCli
  , rippleVersion
  ) where

import Control.Exception (IOException, catch)
import Control.Monad (foldM, unless)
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
  ( auditWorkspaceWith
  , buildDepGraphWith
  , downstreamOf
  , renderDot
  , resolveConfigCommands
  , resolveConfigDeps
  , resolveRepoSelector
  , resolveSelectorMap
  , selectDoctorTools
  , topoWaves
  )
import Ripple.Manifest (splitCommandLine)
import Ripple.Platform (detectColorSupport, formatCommandLabel, resolveMakeCommand, splitLines)
import Ripple.Render
  ( renderDoctorJson
  , renderDoctorReport
  , renderGraphCycle
  , renderGraphJson
  , renderGraphWaves
  , renderProgressLine
  , renderStartLine
  , renderStatusJson
  , renderStatusTable
  , renderStreamLine
  , renderTestJson
  , renderTestSummary
  )
import Ripple.Runner (runTestWavesStreaming)
import Ripple.Tests (runSelfTests)
import Ripple.Types

rippleVersion :: Text
rippleVersion = "1.0.0"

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
  , soKinds     :: Set Text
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
  , goKinds           :: Set Text
  , goDot             :: Bool
  , goJson            :: Bool
  , goNoColor         :: Bool
  } deriving (Eq, Show)

data TestOpts = TestOpts
  { toRoot            :: Maybe FilePath
  , toDownstream      :: Maybe Text
  , toIncludeCompiler :: Maybe Bool
  , toHOnly           :: Bool
  , toKinds           :: Set Text
  , toDirtyOnly       :: Bool
  , toOnly            :: [Text]
  , toSkip            :: [Text]
  , toJobs            :: Maybe Int
  , toTimeout         :: Maybe Int
  , toDryRun          :: Bool
  , toFailFast        :: Bool
  , toKeepLogs        :: Maybe FilePath
  , toStream          :: Bool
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
        && matchesKindFilter (soKinds o) (riKind r)
        && (not (soDirtyOnly o) || isDirty (giDirty (riGit r)))

matchesKindFilter :: Set Text -> RepoKind -> Bool
matchesKindFilter kinds k
  | Set.null kinds = True
  | otherwise      = Set.member (repoKindLabel k) kinds || (isHKind k && Set.member "h" kinds)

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
      graph = buildDepGraphWith includeComp (resolveConfigDeps cfg allRepos) allRepos
      baseSet = case mFocus of
                  Just rid -> downstreamOf graph rid
                  Nothing  -> Map.keysSet (dgNodes graph)
      activeSet = Set.filter (matchGraphKind byId) baseSet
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
  where
    matchGraphKind :: Map.Map RepoId RepoInfo -> RepoId -> Bool
    matchGraphKind byId rid =
      case Map.lookup rid byId of
        Nothing -> False
        Just r  ->
          (not (goHOnly opts) || isHKind (riKind r))
            && matchesKindFilter (goKinds opts) (riKind r)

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
      graph        = buildDepGraphWith graphComp (resolveConfigDeps cfg allRepos) allRepos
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
      let rawCfgCmds = resolveConfigCommands cfg allRepos
      cfgRepoCommands <- parseSelectedCommands selectedSet rawCfgCmds
      let preSkip = buildPreSkipMap byId selectedSet onlySet explicitComp
          cfgRepoTimeouts = resolveSelectorMap allRepos (wcRepoTimeouts cfg)
          effectiveRepoTimeouts =
            case toTimeout opts of
              Just _  -> Map.empty
              Nothing -> cfgRepoTimeouts
          rOpts = RunnerOpts
            { roJobs         = fromMaybe (fromMaybe (roJobs defaultRunnerOpts) (wcJobs cfg)) (toJobs opts)
            , roTimeoutSec   = fromMaybe (fromMaybe (roTimeoutSec defaultRunnerOpts) (wcTimeout cfg)) (toTimeout opts)
            , roRepoTimeouts = effectiveRepoTimeouts
            , roRepoCommands = cfgRepoCommands
            , roFailFast     = toFailFast opts
            , roDryRun       = toDryRun opts
            , roKeepLogs     = toKeepLogs opts
            , roStream       = toStream opts && not (toJson opts)
            }
          emitLine txt =
            unless (toJson opts) $
              (TIO.putStrLn txt >> hFlush stdout)
                `catch` (\(_ :: IOException) -> pure ())
          onStart waveIdx rid cmdLabel =
            emitLine (renderStartLine useColor waveIdx rid cmdLabel)
          onStreamLine rid line =
            emitLine (renderStreamLine useColor rid line)
          onResult res =
            emitLine (renderProgressLine useColor res)
      t0 <- getMonotonicTimeNSec
      results <- runTestWavesStreaming rOpts graph waves preSkip onStart onStreamLine onResult
      t1 <- getMonotonicTimeNSec
      let elapsed = fromIntegral (t1 - t0) / (1.0e9 :: Double)
      if toJson opts
        then TIO.putStrLn (renderTestJson root rOpts elapsed waves results)
        else TIO.putStr (renderTestSummary useColor rOpts elapsed results)
      whenAnyFailure results
  where
    parseSelectedCommands
      :: Set RepoId
      -> Map.Map RepoId Text
      -> IO (Map.Map RepoId (FilePath, [String], Text))
    parseSelectedCommands selSet rawCmds =
      foldM step Map.empty (Set.toAscList selSet)
      where
        step acc rid =
          case Map.lookup rid rawCmds of
            Nothing -> pure acc
            Just rawCmd ->
              case splitCommandLine rawCmd of
                Nothing ->
                  dieWith 2 ("invalid configured command for '" <> rid <> "': " <> rawCmd)
                Just (exe, args) ->
                  pure (Map.insert rid (exe, args, formatCommandLabel exe args) acc)

    matchTestFilters :: TestOpts -> Map.Map RepoId RepoInfo -> RepoId -> Bool
    matchTestFilters o byId rid =
      case Map.lookup rid byId of
        Nothing -> False
        Just r  ->
          (not (toHOnly o) || isHKind (riKind r))
            && matchesKindFilter (toKinds o) (riKind r)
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
  (repos, cfg) <- discoverWorkspace root
  let toolNames = selectDoctorTools cfg repos makeExe
  tools <- mapM checkTool toolNames
  issues <- auditWorkspaceWith cfg repos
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
    versionArgs :: [String]
    versionArgs = case T.toLower name of
      "go"  -> ["version"]
      "zig" -> ["version"]
      _     -> ["--version"]

    probeVersion :: FilePath -> IO (Maybe Text)
    probeVersion exe =
      (do
        (code, out, err) <- readProcessWithExitCode exe versionArgs ""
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
defaultStatusOpts = StatusOpts Nothing False Set.empty False False False False

defaultGraphOpts :: GraphOpts
defaultGraphOpts = GraphOpts Nothing Nothing False False Set.empty False False False

defaultTestOpts :: TestOpts
defaultTestOpts = TestOpts
  { toRoot            = Nothing
  , toDownstream      = Nothing
  , toIncludeCompiler = Nothing
  , toHOnly           = False
  , toKinds           = Set.empty
  , toDirtyOnly       = False
  , toOnly            = []
  , toSkip            = []
  , toJobs            = Nothing
  , toTimeout         = Nothing
  , toDryRun          = False
  , toFailFast        = False
  , toKeepLogs        = Nothing
  , toStream          = False
  , toJson            = False
  , toNoColor         = False
  }

defaultDoctorOpts :: DoctorOpts
defaultDoctorOpts = DoctorOpts Nothing False False

parseStatusOpts :: StatusOpts -> [String] -> Either Text StatusOpts
parseStatusOpts o [] = Right o
parseStatusOpts o ("--root" : dir : xs) = parseStatusOpts (o { soRoot = Just dir }) xs
parseStatusOpts _ ["--root"]            = Left "--root requires a directory argument"
parseStatusOpts o ("--h-only" : xs)     = parseStatusOpts (o { soHOnly = True }) xs
parseStatusOpts o ("--kind" : csv : xs) = parseKindSet csv >>= \ks -> parseStatusOpts (o { soKinds = Set.union (soKinds o) ks }) xs
parseStatusOpts _ ["--kind"]            = Left "--kind requires a comma-separated list of kinds"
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
parseGraphOpts o ("--kind" : csv : xs)         = parseKindSet csv >>= \ks -> parseGraphOpts (o { goKinds = Set.union (goKinds o) ks }) xs
parseGraphOpts _ ["--kind"]                    = Left "--kind requires a comma-separated list of kinds"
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
parseTestOpts o ("--kind" : csv : xs)         = parseKindSet csv >>= \ks -> parseTestOpts (o { toKinds = Set.union (toKinds o) ks }) xs
parseTestOpts _ ["--kind"]                    = Left "--kind requires a comma-separated list of kinds"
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
parseTestOpts o ("--stream" : xs)             = parseTestOpts (o { toStream = True }) xs
parseTestOpts o ("--verbose" : xs)            = parseTestOpts (o { toStream = True }) xs
parseTestOpts o ("-v" : xs)                   = parseTestOpts (o { toStream = True }) xs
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

validKindTokens :: [Text]
validKindTokens =
  [ "h", "h-compiler", "h-mono", "h-pkg"
  , "rust", "go", "node", "python", "haskell"
  , "zig", "make", "git"
  ]

parseKindSet :: String -> Either Text (Set Text)
parseKindSet raw = do
  let toks = map T.toLower (splitCsv raw)
  if null toks
    then Left "--kind requires at least one kind label"
    else do
      mapM_ validate toks
      Right (Set.fromList toks)
  where
    validate tok
      | tok `elem` validKindTokens = Right ()
      | otherwise = Left $
          "unknown kind '" <> tok <> "' (expected one of: "
            <> T.intercalate ", " validKindTokens <> ")"

usageText :: Text
usageText = T.unlines
  [ "ripple " <> rippleVersion <> " - Multi-repo status matrix, dependency graph, doctor, and streaming parallel test runner"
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
  , "  --kind LIST                 Filter by comma-separated kinds (e.g. rust,go,h)"
  , "  --h-only                    Show only H compiler, monorepo, and package repos"
  , "  --dirty-only                Show only repositories with uncommitted changes"
  , "  --nested                    Include depth-2 nested packages in table"
  , ""
  , "graph options:"
  , "  --downstream NAME           Show transitive dependents of NAME"
  , "  --include-compiler          Wire H compiler repo as implicit toolchain root"
  , "  --kind LIST                 Restrict graph view to comma-separated kinds"
  , "  --h-only                    Restrict graph view to H repositories"
  , "  --dot                       Output Graphviz DOT graph"
  , ""
  , "test options:"
  , "  --downstream NAME           Test transitive dependents of NAME"
  , "  --include-compiler          Include H compiler repo as Wave 0 root"
  , "  --kind LIST                 Test only comma-separated kinds (e.g. rust,go,h)"
  , "  --h-only                    Test only H repositories"
  , "  --dirty-only                Test only dirty repositories"
  , "  --only LIST                 Comma-separated repository IDs or names to run"
  , "  --skip LIST                 Comma-separated repository IDs or names to skip"
  , "  --jobs N, -j N              Parallel worker count per wave (default: 4)"
  , "  --timeout SECS              Per-repository timeout in seconds (default: 120)"
  , "  --dry-run                   Print planned waves and commands without running"
  , "  --fail-fast                 Stop scheduling remaining work after first failure"
  , "  --keep-logs DIR             Write full output logs for failed/timed-out repos"
  , "  --stream, --verbose, -v     Stream live subprocess output lines prefixed by repo"
  ]
