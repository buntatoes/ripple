{-# LANGUAGE OverloadedStrings #-}

-- | Unit and temporary-workspace integration test suite invoked by
-- @ripple self-test@.
module Ripple.Tests
  ( runSelfTests
  ) where

import Control.Exception (bracket)
import Control.Monad (when)
import Data.IORef (modifyIORef', newIORef, readIORef)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import GHC.Clock (getMonotonicTimeNSec)
import System.Directory
  ( createDirectoryIfMissing
  , doesFileExist
  , getTemporaryDirectory
  , removeDirectoryRecursive
  )
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.Process (CreateProcess (..), proc, readCreateProcessWithExitCode)

import Ripple.Discovery (discoverWorkspace)
import Ripple.Git (compactRelAge, parseDescribeLong, parseLastCommitLine, parsePorcelainV2)
import Ripple.Graph
  ( auditWorkspace
  , auditWorkspaceWith
  , buildDepGraph
  , buildDepGraphWith
  , downstreamOf
  , renderDot
  , resolveConfigCommands
  , resolveConfigDeps
  , resolveLexicalPath
  , resolveRepoSelector
  , selectDoctorTools
  , topoWaves
  )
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
  , splitCommandLine
  , stripTomlComment
  )
import Ripple.Platform
  ( failTestMakefileRecipe
  , formatCommandLabel
  , normalizeRepoId
  , resolveMakeCommand
  , selectMakeCommand
  , shouldUseColor
  , slowTestMakefileRecipe
  , splitLines
  , toDisplayPath
  )
import Ripple.Render
  ( JVal (..)
  , encodeJson
  , renderDoctorJson
  , renderDoctorReport
  , renderStartLine
  , renderStatusJson
  , renderStreamLine
  , renderTestJson
  )
import Ripple.Runner
  ( runCommandWithTimeoutStreaming
  , runTestWaves
  , runTestWavesStreaming
  , sanitizeRepoId
  , selectTestCommandWith
  )
import Ripple.Types

data TestCase = TestCase
  { tcTitle :: Text
  , tcRun   :: IO (Either Text ())
  }

assertEq :: (Eq a, Show a) => Text -> a -> a -> Either Text ()
assertEq label expected actual
  | expected == actual = Right ()
  | otherwise = Left $
      label <> ": expected " <> T.pack (show expected)
        <> ", got " <> T.pack (show actual)

assertBool :: Text -> Bool -> Either Text ()
assertBool _ True  = Right ()
assertBool msg False = Left msg

-- | Execute the full self-test suite and return 'True' if every test passes.
runSelfTests :: IO Bool
runSelfTests = do
  let tests = unitTests ++ integrationTests
  results <- mapM runOne tests
  let passed = length [ () | (_, Right ()) <- results ]
      failed = [ (name, err) | (name, Left err) <- results ]
  TIO.putStrLn $ "\nSelf-test summary: "
    <> T.pack (show passed) <> "/" <> T.pack (show (length tests)) <> " passed"
  mapM_ (\(n, e) -> TIO.putStrLn ("  FAIL " <> n <> ": " <> e)) failed
  pure (null failed)
  where
    runOne :: TestCase -> IO (Text, Either Text ())
    runOne tc = do
      res <- tcRun tc
      case res of
        Right () -> TIO.putStrLn ("  PASS  " <> tcTitle tc)
        Left err -> TIO.putStrLn ("  FAIL  " <> tcTitle tc <> " (" <> err <> ")")
      pure (tcTitle tc, res)

-- ---------------------------------------------------------------------------
-- Unit tests
-- ---------------------------------------------------------------------------

unitTests :: [TestCase]
unitTests =
  [ TestCase "manifest: [package] + local path + dev-dependencies" testManifestTable
  , TestCase "manifest: flat top-level keys + inline comments" testManifestFlat
  , TestCase "manifest: [build] entry fallback + inline github/path tables" testManifestInline
  , TestCase "makefile: explicit test target detection" testMakefileDetection
  , TestCase "changelog: unreleased parsing and drift rules" testChangelogAndDrift
  , TestCase "git: porcelain v2, describe --long, relative age" testGitParsers
  , TestCase "config: .ripple.conf flat keys and [skip] section" testWorkspaceConfig
  , TestCase "config: .ripple.conf per-repo timeout overrides" testWorkspaceConfigTimeouts
  , TestCase "config: .ripple.conf extended keys and sections" testWorkspaceConfigExtended
  , TestCase "manifest: Cargo.toml parser" testCargoToml
  , TestCase "manifest: go.mod parser" testGoMod
  , TestCase "manifest: package.json parser and test script check" testPackageJson
  , TestCase "manifest: pyproject.toml parser" testPyprojectToml
  , TestCase "manifest: .cabal parser and test-suite check" testCabalFile
  , TestCase "manifest: build.zig.zon parser" testBuildZigZon
  , TestCase "command: quote-aware splitCommandLine" testSplitCommandLine
  , TestCase "graph: lexical path resolution and diamond topo waves" testGraphDiamond
  , TestCase "graph: compiler root and downstream closure" testGraphCompilerAndDownstream
  , TestCase "graph: cycle detection (2-node, 3-node, self-loop)" testGraphCycles
  , TestCase "graph: DOT rendering and selector resolution" testGraphDotAndSelector
  , TestCase "render: JSON string escaping" testJsonEscaping
  , TestCase "render: streaming start/output lines and JSON stream field" testRenderStreaming
  , TestCase "render: doctor report and JSON handle hvc checks" testDoctorHvcRender
  , TestCase "platform: CRLF and BOM parsing across manifest, make, changelog, conf, git" testCrlfParsing
  , TestCase "platform: backslash and cross-OS path normalization" testCrossOsPaths
  , TestCase "platform: make command selection and terminal color detection" testPlatformMakeAndColor
  ]

testManifestTable :: IO (Either Text ())
testManifestTable = pure $ do
  let src = T.unlines
        [ "[package]"
        , "name = \"demo-app\""
        , "version = \"0.3.1\""
        , "license = \"BSD-3-Clause\""
        , "entry = \"src/main.hln\""
        , ""
        , "[dependencies]"
        , "hlwin = \"../hllibs/hlwin\""
        , "hl_audio = \"../hllibs/hl_audio\""
        , ""
        , "[dev-dependencies]"
        , "testkit = \"../testkit\""
        ]
      mf = parseHManifest src
  assertEq "name" (Just "demo-app") (mfName mf)
  assertEq "version" (Just "0.3.1") (mfVersion mf)
  assertEq "license" (Just "BSD-3-Clause") (mfLicense mf)
  assertEq "entry" (Just "src/main.hln") (mfEntry mf)
  assertEq "deps"
    [ ManifestDep "hlwin" (DepLocalPath "../hllibs/hlwin") False
    , ManifestDep "hl_audio" (DepLocalPath "../hllibs/hl_audio") False
    , ManifestDep "testkit" (DepLocalPath "../testkit") True
    ]
    (mfDeps mf)

testManifestFlat :: IO (Either Text ())
testManifestFlat = pure $ do
  let src = T.unlines
        [ "# header comment"
        , "name = \"app\" # trailing comment"
        , "version = \"0.2.0\""
        , "license = \"MIT#custom\""
        , "entry = \"src/c_abi.hln\""
        ]
      mf = parseHManifest src
  assertEq "stripTomlComment preserves # in string" "a = \"x#y\" " (stripTomlComment "a = \"x#y\" # c")
  assertEq "flat name" (Just "app") (mfName mf)
  assertEq "flat license with #" (Just "MIT#custom") (mfLicense mf)
  assertEq "flat entry" (Just "src/c_abi.hln") (mfEntry mf)

testManifestInline :: IO (Either Text ())
testManifestInline = pure $ do
  let src = T.unlines
        [ "[package]"
        , "name = \"shade\""
        , "version = \"0.1.2\""
        , ""
        , "[build]"
        , "entry = \"src/lib.hln\""
        , ""
        , "[dependencies]"
        , "hlwin = { github = \"example/hllibs\", tag = \"v0.4.2\", subdir = \"hlwin\" }"
        , "local_mod = { path = \"../local_mod\" }"
        ]
      mf = parseHManifest src
  assertEq "build entry" (Just "src/lib.hln") (mfEntry mf)
  assertEq "inline deps"
    [ ManifestDep "hlwin" (DepGitHub "example/hllibs" (Just "v0.4.2") (Just "hlwin")) False
    , ManifestDep "local_mod" (DepLocalPath "../local_mod") False
    ]
    (mfDeps mf)

testMakefileDetection :: IO (Either Text ())
testMakefileDetection = pure $ do
  assertBool "simple test:" (hasMakeTestTarget "all:\n\techo hi\ntest:\n\thlc test\n")
  assertBool "test with deps" (hasMakeTestTarget ".PHONY: all test\ntest: build\n\t./run\n")
  assertBool "multi-target test" (hasMakeTestTarget "check test: all\n\t./run\n")
  assertBool "ignores PHONY only" (not (hasMakeTestTarget ".PHONY: test\nall:\n\techo hi\n"))
  assertBool "ignores assignment" (not (hasMakeTestTarget "test := 1\nall:\n\techo $(test)\n"))
  assertBool "ignores test-unit" (not (hasMakeTestTarget "test-unit:\n\techo ok\n"))
  assertBool "ignores comment & recipe" (not (hasMakeTestTarget "# test:\nall:\n\ttest: foo\n"))

testChangelogAndDrift :: IO (Either Text ())
testChangelogAndDrift = pure $ do
  assertEq "no unreleased" ChangelogNoUnreleased (parseChangelog "# Changelog\n\n## [0.1.0]\n- Init\n")
  assertEq "empty unreleased with heading only"
    ChangelogUnreleasedEmpty
    (parseChangelog "# Changelog\n\n## [Unreleased]\n\n### Added\n\n<!-- todo -->\n\n## [0.1.0]\n- Init\n")
  assertEq "populated unreleased"
    (ChangelogUnreleasedOk 2)
    (parseChangelog "# Changelog\n\n## [Unreleased]\n\n### Added\n- Feature A\n- Feature B\n\n## [0.1.0]\n- Init\n")
  let dirtyTesting = emptyGitInfo
        { giIsGitRepo = True
        , giBranch    = "testing"
        , giDirty     = DirtyCounts 0 1 0
        }
      untaggedTesting = emptyGitInfo
        { giIsGitRepo       = True
        , giBranch          = "testing"
        , giLatestTag       = Just "v0.1.0"
        , giCommitsSinceTag = Just 2
        }
      dirtyMain = dirtyTesting { giBranch = "main" }
  assertBool "drift on dirty non-main empty changelog"
    (computeChangelogDrift False dirtyTesting ChangelogUnreleasedEmpty)
  assertBool "drift on untagged non-main missing changelog"
    (computeChangelogDrift False untaggedTesting ChangelogMissing)
  assertBool "no drift when unreleased populated"
    (not (computeChangelogDrift False dirtyTesting (ChangelogUnreleasedOk 1)))
  assertBool "no drift on main branch"
    (not (computeChangelogDrift False dirtyMain ChangelogUnreleasedEmpty))
  assertBool "no drift on nested package"
    (not (computeChangelogDrift True dirtyTesting ChangelogMissing))

testGitParsers :: IO (Either Text ())
testGitParsers = pure $ do
  let statusTxt = T.unlines
        [ "# branch.oid 0123456789abcdef0123456789abcdef01234567"
        , "# branch.head testing"
        , "# branch.upstream origin/testing"
        , "# branch.ab +3 -1"
        , "1 M. N... 100644 100644 100644 a b src/a.hs"
        , "1 .M N... 100644 100644 100644 a b src/b.hs"
        , "1 MM N... 100644 100644 100644 a b src/c.hs"
        , "? untracked.txt"
        ]
      gi = parsePorcelainV2 statusTxt
  assertEq "branch" "testing" (giBranch gi)
  assertEq "detached" False (giDetached gi)
  assertEq "headShort" (Just "0123456") (giHeadShort gi)
  assertEq "ahead" (Just 3) (giAhead gi)
  assertEq "behind" (Just 1) (giBehind gi)
  assertEq "dirty" (DirtyCounts 2 2 1) (giDirty gi)
  let det = parsePorcelainV2 "# branch.head (detached)\n"
  assertEq "detached flag" True (giDetached det)
  assertEq "describe hyphenated tag" (Just ("v0.3.3-rc1", 4)) (parseDescribeLong "v0.3.3-rc1-4-gabcdef1\n")
  assertEq "describe exact tag" (Just ("v1.0.0", 0)) (parseDescribeLong "v1.0.0-0-g1234567")
  assertEq "last commit line" (Just (1700000000, "2 days ago")) (parseLastCommitLine "1700000000\t2 days ago\n")
  assertEq "compact age hours" "5h ago" (compactRelAge "5 hours ago")
  assertEq "compact age days" "1d ago" (compactRelAge "1 day ago")

testWorkspaceConfig :: IO (Either Text ())
testWorkspaceConfig = pure $ do
  let txt = T.unlines
        [ "# workspace defaults"
        , "jobs = 6"
        , "timeout = 90"
        , "include_compiler = true"
        , "skip = legacy, scratch"
        , ""
        , "[skip]"
        , "heavy-bench"
        , "archived = true"
        , "keep-me = false"
        ]
      cfg = parseWorkspaceConfig txt
  assertEq "jobs" (Just 6) (wcJobs cfg)
  assertEq "timeout" (Just 90) (wcTimeout cfg)
  assertEq "include_compiler" (Just True) (wcIncludeCompiler cfg)
  assertEq "skip list" ["legacy", "scratch", "heavy-bench", "archived"] (wcSkip cfg)
  assertEq "empty repo timeouts by default" Map.empty (wcRepoTimeouts cfg)

testWorkspaceConfigTimeouts :: IO (Either Text ())
testWorkspaceConfigTimeouts = pure $ do
  let secTxt = T.unlines
        [ "timeout = 60"
        , "timeout.bench = 300 # benchmark suite"
        , "timeout.hllibs/hlgui = 240"
        , "timeout.hllibs\\hlwin = 180"
        , "timeout.\"hllibs\\\\hlnet\" = \"150\""
        , "timeout.MixedCase = 95"
        , "timeout.bad_zero = 0"
        , "timeout.bad_neg = -10"
        , "timeout.bad_str = fast"
        , "timeout. = 45"
        , ""
        , "[timeout]"
        , "bench = 360 # section overrides flat value"
        , "bench = 0 # invalid value does not clobber valid entry"
        , "\"hllibs\\\\hlgpu\" = 420"
        , "'hllibs\\hlaudio' = 190"
        , "zero_repo = 0"
        , "neg_repo = -5"
        , "invalid_repo = nope"
        , "/// = 50"
        , ""
        , "[other]"
        , "timeout.ignored = 999"
        ]
      cfg = parseWorkspaceConfig secTxt
  assertEq "global timeout" (Just 60) (wcTimeout cfg)
  assertEq "[timeout] + flat dotted overrides"
    (Map.fromList
      [ ("MixedCase", 95)
      , ("bench", 360)
      , ("hllibs/hlaudio", 190)
      , ("hllibs/hlgpu", 420)
      , ("hllibs/hlgui", 240)
      , ("hllibs/hlnet", 150)
      , ("hllibs/hlwin", 180)
      ])
    (wcRepoTimeouts cfg)

  let aliasTxt =
        "\xFEFFtimeout.win\\flat = 110\r\n"
          <> "[timeouts]\r\n"
          <> "win\\nested\\ = 220 # trailing slash + backslash\r\n"
          <> "bad = -1\r\n"
      aliasCfg = parseWorkspaceConfig aliasTxt
  assertEq "[timeouts] alias + CRLF/BOM/backslash normalization"
    (Map.fromList [("win/flat", 110), ("win/nested", 220)])
    (wcRepoTimeouts aliasCfg)

  let emptyJson = renderTestJson "/ws" defaultRunnerOpts 0.5 [] []
      popOpts   = defaultRunnerOpts
        { roTimeoutSec   = 60
        , roRepoTimeouts = Map.fromList [("bench", 300), ("hllibs/hlgui", 240)]
        , roRepoCommands = Map.fromList [("app", ("cargo", ["test"], "cargo test"))]
        }
      popJson   = renderTestJson "/ws" popOpts 1.2 [] []
  assertBool "renderTestJson empty repo_timeouts"
    (T.isInfixOf "\"repo_timeouts\": {}" emptyJson)
  assertBool "renderTestJson empty repo_commands"
    (T.isInfixOf "\"repo_commands\": {}" emptyJson)
  assertBool "renderTestJson populated bench timeout"
    (T.isInfixOf "\"bench\": 300" popJson)
  assertBool "renderTestJson populated nested timeout"
    (T.isInfixOf "\"hllibs/hlgui\": 240" popJson)
  assertBool "renderTestJson populated repo_commands"
    (T.isInfixOf "\"app\": \"cargo test\"" popJson)

testWorkspaceConfigExtended :: IO (Either Text ())
testWorkspaceConfigExtended = pure $ do
  let txt = T.unlines
        [ "\xFEFF" <> "check_changelog = false"
        , "nested = false"
        , "ignore = sandbox, cache\\tmp"
        , "tools = git, cargo"
        , "cmd.MyApp = \"cargo test --all-features\""
        , "command.QuotedMulti = \"sh\" \"-c\" \"echo hi\""
        , "deps.MyApp = CoreLib, Util"
        , "depends.Other = Base"
        , ""
        , "[commands]"
        , "WebApp = 'npm run ci #1' # comment"
        , ""
        , "[command]"
        , "CliApp = pytest -q"
        , ""
        , "[test]"
        , "Custom = git --version"
        , ""
        , "[deps]"
        , "WebApp = Api, Shared"
        , ""
        , "[depends]"
        , "CliApp = CoreLib"
        , ""
        , "[ignore]"
        , "scratch"
        , "old-demo = true"
        , "keep-demo = false"
        , ""
        , "[tools]"
        , "go"
        , "zig = true"
        , "unused = false"
        ]
      cfg = parseWorkspaceConfig (T.replace "\n" "\r\n" txt)
  assertEq "check_changelog" (Just False) (wcCheckChangelog cfg)
  assertEq "nested" (Just False) (wcNested cfg)
  assertEq "ignore list" ["sandbox", "cache/tmp", "scratch", "old-demo"] (wcIgnore cfg)
  assertEq "tools list" ["git", "cargo", "go", "zig"] (wcTools cfg)
  assertEq "repo commands preserve case and multi-quote"
    (Map.fromList
      [ ("CliApp", "pytest -q")
      , ("Custom", "git --version")
      , ("MyApp", "cargo test --all-features")
      , ("QuotedMulti", "\"sh\" \"-c\" \"echo hi\"")
      , ("WebApp", "npm run ci #1")
      ])
    (wcRepoCommands cfg)
  assertEq "repo deps preserve case"
    (Map.fromList
      [ ("CliApp", ["CoreLib"])
      , ("MyApp", ["CoreLib", "Util"])
      , ("Other", ["Base"])
      , ("WebApp", ["Api", "Shared"])
      ])
    (wcRepoDeps cfg)

testCargoToml :: IO (Either Text ())
testCargoToml = pure $ do
  let src = "\xFEFF" <> T.intercalate "\r\n"
        [ "[package]"
        , "name = \"my-crate\""
        , "version = \"0.4.0\""
        , "license = \"Apache-2.0\""
        , ""
        , "[dependencies]"
        , "serde = \"1.0\""
        , "core_lib = { path = \"../core_lib\", version = \"0.1\" }"
        , "remote_only = { version = \"2.0\" }"
        , ""
        , "[dev-dependencies]"
        , "test_util = { path = \"../test_util\" }"
        , ""
        , "[build-dependencies]"
        , "gen_code = { path = \"../gen_code\" }"
        , ""
        , "[dependencies.\"Extra-Dep\"]"
        , "path = \"../extra_dep\""
        , ""
        , "[dependencies.non_local]"
        , "version = \"1.2.3\""
        ]
      mf = parseCargoToml src
  assertEq "cargo name" (Just "my-crate") (mfName mf)
  assertEq "cargo version" (Just "0.4.0") (mfVersion mf)
  assertEq "cargo license" (Just "Apache-2.0") (mfLicense mf)
  assertEq "cargo local path deps"
    [ ManifestDep "core_lib" (DepLocalPath "../core_lib") False
    , ManifestDep "test_util" (DepLocalPath "../test_util") True
    , ManifestDep "gen_code" (DepLocalPath "../gen_code") False
    , ManifestDep "Extra-Dep" (DepLocalPath "../extra_dep") False
    ]
    (mfDeps mf)

testGoMod :: IO (Either Text ())
testGoMod = pure $ do
  let src = "\xFEFF" <> T.intercalate "\r\n"
        [ "module example.com/org/service // root module"
        , ""
        , "go 1.23"
        , ""
        , "replace example.com/org/lib v0.1.0 => ../lib"
        , "replace example.com/org/remote => example.com/fork/remote v1.2.3"
        , ""
        , "replace ("
        , "\texample.com/org/posix => /opt/mods/posix"
        , "\texample.com/org/win1 => C:/work/win1"
        , "\texample.com/org/win2 => D:\\work\\win2"
        , "\texample.com/org/rel => ./sub/rel"
        , "\texample.com/org/ver => example.com/other/ver v0.2.0"
        , ")"
        ]
      mf = parseGoMod src
  assertEq "go module name" (Just "service") (mfName mf)
  assertEq "go local replaces"
    [ ManifestDep "lib" (DepLocalPath "../lib") False
    , ManifestDep "posix" (DepLocalPath "/opt/mods/posix") False
    , ManifestDep "win1" (DepLocalPath "C:/work/win1") False
    , ManifestDep "win2" (DepLocalPath "D:\\work\\win2") False
    , ManifestDep "rel" (DepLocalPath "./sub/rel") False
    ]
    (mfDeps mf)

testPackageJson :: IO (Either Text ())
testPackageJson = pure $ do
  let src = "\xFEFF" <> T.intercalate "\r\n"
        [ "{"
        , "  \"name\": \"web-app\\u0021\","
        , "  \"version\": \"1.2.3\","
        , "  \"license\": \"MIT\","
        , "  \"scripts\": {"
        , "    \"test\": \"node --test\""
        , "  },"
        , "  \"dependencies\": {"
        , "    \"shared\": \"file:../shared\","
        , "    \"lodash\": \"^4.17.21\""
        , "  },"
        , "  \"devDependencies\": {"
        , "    \"kit\": \"link:../kit\""
        , "  },"
        , "  \"peerDependencies\": {"
        , "    \"peer-lib\": \"file:../peer\""
        , "  },"
        , "  \"optionalDependencies\": {"
        , "    \"opt-lib\": \"link:../opt\""
        , "  },"
        , "  \"meta\": { \"tags\": [\"a\", \"b\\n\\\"c\\\"\"], \"count\": 2, \"flag\": true, \"empty\": null }"
        , "}"
        ]
      mf = parsePackageJson src
  assertEq "pkg name with unicode escape" (Just "web-app!") (mfName mf)
  assertEq "pkg version" (Just "1.2.3") (mfVersion mf)
  assertEq "pkg license" (Just "MIT") (mfLicense mf)
  assertEq "pkg local deps"
    [ ManifestDep "shared" (DepLocalPath "../shared") False
    , ManifestDep "kit" (DepLocalPath "../kit") True
    , ManifestDep "peer-lib" (DepLocalPath "../peer") False
    , ManifestDep "opt-lib" (DepLocalPath "../opt") False
    ]
    (mfDeps mf)
  assertBool "real test script detected" (hasPackageJsonTestScript src)
  assertBool "default npm stub rejected"
    (not (hasPackageJsonTestScript "{\"scripts\":{\"test\":\"echo \\\"Error: no test specified\\\" && exit 1\"}}"))
  assertBool "empty test script rejected"
    (not (hasPackageJsonTestScript "{\"scripts\":{\"test\":\"   \"}}"))
  assertBool "missing scripts rejected"
    (not (hasPackageJsonTestScript "{\"name\":\"no-scripts\"}"))
  assertEq "invalid JSON yields emptyManifest" emptyManifest (parsePackageJson "{invalid")
  assertBool "invalid JSON test script false" (not (hasPackageJsonTestScript "{invalid"))

testPyprojectToml :: IO (Either Text ())
testPyprojectToml = pure $ do
  let pep621 = "\xFEFF" <> T.intercalate "\r\n"
        [ "[project]"
        , "name = \"py-lib\""
        , "version = \"0.5.0\""
        , "license = { text = \"BSD-3-Clause\" }"
        , ""
        , "[tool.poetry]"
        , "name = \"ignored-poetry-name\""
        , "version = \"9.9.9\""
        , "license = \"MIT\""
        ]
      mf1 = parsePyprojectToml pep621
  assertEq "pyproject [project] name" (Just "py-lib") (mfName mf1)
  assertEq "pyproject [project] version" (Just "0.5.0") (mfVersion mf1)
  assertEq "pyproject [project] inline license" (Just "BSD-3-Clause") (mfLicense mf1)

  let poetry = T.unlines
        [ "[tool.poetry]"
        , "name = \"poetry-app\""
        , "version = \"0.2.1\""
        , "license = \"MIT\""
        ]
      mf2 = parsePyprojectToml poetry
  assertEq "poetry fallback name" (Just "poetry-app") (mfName mf2)
  assertEq "poetry fallback version" (Just "0.2.1") (mfVersion mf2)
  assertEq "poetry fallback license" (Just "MIT") (mfLicense mf2)

testCabalFile :: IO (Either Text ())
testCabalFile = pure $ do
  let src = "\xFEFF" <> T.intercalate "\r\n"
        [ "cabal-version: 3.0"
        , "-- leading comment"
        , "name:          demo-hs"
        , "version:       0.7.0"
        , "license:       BSD-3-Clause"
        , ""
        , "library"
        , "  name: ignored-stanza-field"
        , "  -- test-suite commented-out"
        , "  test-suite indented-ignored"
        , ""
        , "Test-Suite demo-tests"
        , "  type: exitcode-stdio-1.0"
        ]
      mf = parseCabalFile src
  assertEq "cabal name" (Just "demo-hs") (mfName mf)
  assertEq "cabal version" (Just "0.7.0") (mfVersion mf)
  assertEq "cabal license" (Just "BSD-3-Clause") (mfLicense mf)
  assertBool "cabal detects top-level test-suite" (hasCabalTestSuite src)
  assertBool "cabal ignores commented/indented test-suite"
    (not (hasCabalTestSuite "name: x\n-- test-suite nope\nlibrary\n  test-suite nope2\n"))

testBuildZigZon :: IO (Either Text ())
testBuildZigZon = pure $ do
  let enumZon = "\xFEFF" <> T.intercalate "\r\n"
        [ ".{"
        , "    .name = .zig_app, // enum literal syntax"
        , "    .version = \"0.3.0\","
        , "    .dependencies = .{"
        , "        .core = .{ .path = \"../zig_core\" },"
        , "        .remote = .{"
        , "            .url = \"https://example.com/pkg.tar.gz\","
        , "            .hash = \"1220deadbeef\","
        , "        },"
        , "    },"
        , "}"
        ]
      mf1 = parseBuildZigZon enumZon
  assertEq "zon enum name" (Just "zig_app") (mfName mf1)
  assertEq "zon version" (Just "0.3.0") (mfVersion mf1)
  assertEq "zon local path deps"
    [ManifestDep "core" (DepLocalPath "../zig_core") False]
    (mfDeps mf1)

  let strZon = ".{ .name = \"zig-lib\", .version = \"1.0.0\", .dependencies = .{ .util = .{ .path = \"../util\" } } }"
      mf2 = parseBuildZigZon strZon
  assertEq "zon string name" (Just "zig-lib") (mfName mf2)
  assertEq "zon single-line dep"
    [ManifestDep "util" (DepLocalPath "../util") False]
    (mfDeps mf2)

testSplitCommandLine :: IO (Either Text ())
testSplitCommandLine = pure $ do
  assertEq "simple command"
    (Just ("cargo", ["test", "--all-features"]))
    (splitCommandLine "  cargo   test\t--all-features  ")
  assertEq "single quotes keep backslash literal"
    (Just ("cmd", ["a\\b c", "d"]))
    (splitCommandLine "cmd 'a\\b c' d")
  assertEq "double quotes allow escapes"
    (Just ("git", ["log", "-1", "--format=msg: \"hi\" \\"]))
    (splitCommandLine "git log -1 \"--format=msg: \\\"hi\\\" \\\\\"")
  assertEq "empty quoted argument preserved"
    (Just ("cmd", ["", "arg"]))
    (splitCommandLine "cmd \"\" arg")
  assertEq "empty command rejected" Nothing (splitCommandLine "   ")
  assertEq "empty executable rejected" Nothing (splitCommandLine "\"\" arg")
  assertEq "unbalanced single quote rejected" Nothing (splitCommandLine "echo 'oops")
  assertEq "unbalanced double quote rejected" Nothing (splitCommandLine "echo \"oops")
  assertEq "trailing escape rejected" Nothing (splitCommandLine "echo hi\\")

mkDummyRepo :: RepoId -> FilePath -> RepoKind -> Maybe RepoId -> [ManifestDep] -> RepoInfo
mkDummyRepo rid path kind mParent deps = RepoInfo
  { riId             = rid
  , riName           = rid
  , riPath           = path
  , riParentRepo     = mParent
  , riIsNested       = maybe False (const True) mParent
  , riKind           = kind
  , riManifestFile   = if isHKind kind then Just "h.toml" else Nothing
  , riManifest       = if isHKind kind then Just (emptyManifest { mfName = Just rid, mfDeps = deps }) else Nothing
  , riHasMakefile    = True
  , riHasMakeTest    = True
  , riHasBuildZig    = False
  , riHasTestsDir    = False
  , riTestPlan       = RunMakeTest
  , riChangelog      = ChangelogUnreleasedOk 1
  , riChangelogDrift = False
  , riGit            = emptyGitInfo
  }

testGraphDiamond :: IO (Either Text ())
testGraphDiamond = pure $ do
  assertEq "resolveLexicalPath .." "/ws/hllibs/hlgpu" (resolveLexicalPath "/ws/hllibs/hlgraphics" "../hlgpu")
  let a = mkDummyRepo "a" "/ws/a" KindHPackage Nothing []
      b = mkDummyRepo "b" "/ws/b" KindHPackage Nothing [ManifestDep "a" (DepLocalPath "../a") False]
      c = mkDummyRepo "c" "/ws/c" KindHPackage Nothing [ManifestDep "a" (DepLocalPath "../a") False]
      d = mkDummyRepo "d" "/ws/d" KindHPackage Nothing
            [ ManifestDep "b" (DepLocalPath "../b") False
            , ManifestDep "c" (DepLocalPath "../c") False
            ]
      g = buildDepGraph False [a, b, c, d]
  assertEq "diamond topo waves"
    (TopoOk [["a"], ["b", "c"], ["d"]])
    (topoWaves g (Set.fromList ["a", "b", "c", "d"]))

testGraphCompilerAndDownstream :: IO (Either Text ())
testGraphCompilerAndDownstream = pure $ do
  let comp = mkDummyRepo "h-lang" "/ws/h-lang" KindHCompiler Nothing []
      mono = mkDummyRepo "hllibs" "/ws/hllibs" KindHMonorepo Nothing []
      win  = mkDummyRepo "hllibs/hlwin" "/ws/hllibs/hlwin" KindHPackage (Just "hllibs") []
      app  = mkDummyRepo "app" "/ws/app" KindHPackage Nothing
               [ManifestDep "hlwin" (DepLocalPath "../hllibs/hlwin") False]
      misc = mkDummyRepo "misc" "/ws/misc" KindOther Nothing []
      g = buildDepGraph True [comp, mono, win, app, misc]
  assertEq "compiler wave ordering"
    (TopoOk [["h-lang", "misc"], ["hllibs"], ["hllibs/hlwin"], ["app"]])
    (topoWaves g (Set.fromList ["h-lang", "hllibs", "hllibs/hlwin", "app", "misc"]))
  assertEq "downstream of hllibs"
    (Set.fromList ["hllibs/hlwin", "app"])
    (downstreamOf g "hllibs")
  assertEq "downstream of h-lang"
    (Set.fromList ["hllibs", "hllibs/hlwin", "app"])
    (downstreamOf g "h-lang")

testGraphCycles :: IO (Either Text ())
testGraphCycles = pure $ do
  let a = mkDummyRepo "a" "/ws/a" KindHPackage Nothing [ManifestDep "b" (DepLocalPath "../b") False]
      b = mkDummyRepo "b" "/ws/b" KindHPackage Nothing [ManifestDep "a" (DepLocalPath "../a") False]
      g2 = buildDepGraph False [a, b]
  case topoWaves g2 (Set.fromList ["a", "b"]) of
    TopoCycle cyc -> assertBool ("2-cycle closed: " <> T.pack (show cyc)) (length cyc == 3 && take 1 cyc == reverse (take 1 (reverse cyc)))
    TopoOk ws     -> Left ("expected 2-cycle, got waves " <> T.pack (show ws))
  let x = mkDummyRepo "x" "/ws/x" KindHPackage Nothing [ManifestDep "y" (DepLocalPath "../y") False]
      y = mkDummyRepo "y" "/ws/y" KindHPackage Nothing [ManifestDep "z" (DepLocalPath "../z") False]
      z = mkDummyRepo "z" "/ws/z" KindHPackage Nothing [ManifestDep "x" (DepLocalPath "../x") False]
      g3 = buildDepGraph False [x, y, z]
  case topoWaves g3 (Set.fromList ["x", "y", "z"]) of
    TopoCycle cyc -> assertEq "3-cycle length" 4 (length cyc)
    TopoOk ws     -> Left ("expected 3-cycle, got waves " <> T.pack (show ws))
  let s = mkDummyRepo "self" "/ws/self" KindHPackage Nothing [ManifestDep "self" (DepLocalPath ".") False]
      gs = buildDepGraph False [s]
  assertEq "self-cycle" (TopoCycle ["self", "self"]) (topoWaves gs (Set.singleton "self"))

testGraphDotAndSelector :: IO (Either Text ())
testGraphDotAndSelector = pure $ do
  let r1 = mkDummyRepo "hlgpu" "/ws/hlgpu" KindHPackage Nothing []
      r2 = mkDummyRepo "hllibs/hlgpu" "/ws/hllibs/hlgpu" KindHPackage (Just "hllibs") []
      r3 = mkDummyRepo "hllibs/hlwin" "/ws/hllibs/hlwin" KindHPackage (Just "hllibs") []
      rRs = mkDummyRepo "rs-app" "/ws/rs-app" KindRust Nothing []
      rGo = mkDummyRepo "go-app" "/ws/go-app" KindGo Nothing []
      rJs = mkDummyRepo "js-app" "/ws/js-app" KindNode Nothing []
      rPy = mkDummyRepo "py-app" "/ws/py-app" KindPython Nothing []
      rHs = mkDummyRepo "hs-app" "/ws/hs-app" KindHaskell Nothing []
      manual = Map.fromList [("rs-app", ["go-app"])]
      g  = buildDepGraphWith False manual [r1, r2, r3, rRs, rGo, rJs, rPy, rHs]
      dot = renderDot g (Set.fromList ["hlgpu", "hllibs/hlwin", "rs-app", "go-app", "js-app", "py-app", "hs-app"]) (Just "hlgpu")
  assertEq "exact selector beats ambiguous basename" (Right "hlgpu") (resolveRepoSelector [r1, r2, r3] "hlgpu")
  assertEq "unique basename resolves nested pkg" (Right "hllibs/hlwin") (resolveRepoSelector [r1, r2, r3] "hlwin")
  assertBool "DOT header" (T.isInfixOf "digraph ripple {" dot)
  assertBool "DOT node" (T.isInfixOf "\"hlgpu\"" dot)
  assertBool "DOT manual edge style" (T.isInfixOf "#e67e22" dot)
  assertBool "DOT rust color" (T.isInfixOf "#ce422b" dot)
  assertBool "DOT go color" (T.isInfixOf "#00add8" dot)
  assertBool "DOT node color" (T.isInfixOf "#68a063" dot)
  assertBool "DOT python color" (T.isInfixOf "#3776ab" dot)
  assertBool "DOT haskell color" (T.isInfixOf "#5e5086" dot)

testJsonEscaping :: IO (Either Text ())
testJsonEscaping = pure $ do
  let j = encodeJson (JObj [("msg", JStr "line1\n\"quoted\"\\ok"), ("n", JInt 42)])
  assertEq "json output" "{\"msg\":\"line1\\n\\\"quoted\\\"\\\\ok\",\"n\":42}" j

testRenderStreaming :: IO (Either Text ())
testRenderStreaming = pure $ do
  assertEq "plain start line"
    "[W0] START    app                      - make test"
    (renderStartLine False 0 "app" "make test")
  let colorStart = renderStartLine True 2 "hllibs/hlwin" "hlc test tests/"
  assertBool "colored start line has ANSI escape" (T.isInfixOf "\x1b[" colorStart)
  assertBool "colored start line has wave tag" (T.isInfixOf "[W2]" colorStart)
  assertBool "colored start line has START badge" (T.isInfixOf "START" colorStart)
  assertBool "colored start line has repo id" (T.isInfixOf "hllibs/hlwin" colorStart)
  assertBool "colored start line has command" (T.isInfixOf "hlc test tests/" colorStart)
  assertEq "plain stream line"
    "[app] hello world"
    (renderStreamLine False "app" "hello world")
  assertEq "plain empty stream line"
    "[app] "
    (renderStreamLine False "app" "")
  assertEq "colored stream line"
    "\x1b[2m[app]\x1b[0m ok"
    (renderStreamLine True "app" "ok")
  let jsonStreamTrue = renderTestJson "/ws" (defaultRunnerOpts { roStream = True }) 1.25 [["app"]] []
      jsonStreamFalse = renderTestJson "/ws" defaultRunnerOpts 1.25 [["app"]] []
      statusJson = renderStatusJson "/ws"
        [ mkDummyRepo "h_pkg" "/ws/h_pkg" KindHPackage Nothing []
        , mkDummyRepo "plain" "/ws/plain" KindOther Nothing []
        ]
  assertBool "test JSON includes stream=true" (T.isInfixOf "\"stream\": true" jsonStreamTrue)
  assertBool "test JSON includes stream=false" (T.isInfixOf "\"stream\": false" jsonStreamFalse)
  assertBool "status JSON includes manifest string" (T.isInfixOf "\"manifest\": \"h.toml\"" statusJson)
  assertBool "status JSON includes manifest null" (T.isInfixOf "\"manifest\": null" statusJson)

testDoctorHvcRender :: IO (Either Text ())
testDoctorHvcRender = pure $ do
  let toolsFound =
        [ ToolCheck "hlc" (Just "/usr/local/bin/hlc") (Just "hlc 0.4.0")
        , ToolCheck "hvc" (Just "/usr/local/bin/hvc") (Just "hvc 0.1.0")
        ]
      toolsMissing =
        [ ToolCheck "hlc" (Just "/usr/local/bin/hlc") (Just "hlc 0.4.0")
        , ToolCheck "hvc" Nothing Nothing
        ]
      repFound   = renderDoctorReport False "/ws" toolsFound []
      jsonFound  = renderDoctorJson "/ws" toolsFound []
      repMiss    = renderDoctorReport False "/ws" toolsMissing []
      jsonMiss   = renderDoctorJson "/ws" toolsMissing []
  assertBool "doctor report lists found hvc"
    (T.isInfixOf "hvc" repFound && T.isInfixOf "hvc 0.1.0" repFound && T.isInfixOf "0 errors, 0 warnings" repFound)
  assertBool "doctor JSON lists found hvc"
    (T.isInfixOf "\"name\": \"hvc\"" jsonFound && T.isInfixOf "\"found\": true" jsonFound && T.isInfixOf "\"version\": \"hvc 0.1.0\"" jsonFound)
  assertBool "doctor report handles missing hvc without errors"
    (T.isInfixOf "MISSING" repMiss && T.isInfixOf "hvc" repMiss && T.isInfixOf "(not found on PATH)" repMiss && T.isInfixOf "0 errors, 0 warnings" repMiss)
  assertBool "doctor JSON handles missing hvc without errors"
    (T.isInfixOf "\"name\": \"hvc\"" jsonMiss && T.isInfixOf "\"found\": false" jsonMiss && T.isInfixOf "\"path\": null" jsonMiss && T.isInfixOf "\"error_count\": 0" jsonMiss)

testCrlfParsing :: IO (Either Text ())
testCrlfParsing = pure $ do
  let tomlCrlf =
        "\xFEFF[package]\r\nname = \"win-app\"\r\nversion = \"0.2.0\"\r\nentry = \"src\\\\main.hln\"\r\n\r\n"
          <> "[dependencies]\r\nhlwin = \"..\\\\hllibs\\\\hlwin\"\r\n"
      mf = parseHManifest tomlCrlf
  assertEq "CRLF+BOM manifest name" (Just "win-app") (mfName mf)
  assertEq "CRLF+BOM manifest version" (Just "0.2.0") (mfVersion mf)
  assertEq "CRLF+BOM manifest entry" (Just "src\\main.hln") (mfEntry mf)
  assertEq "CRLF+BOM manifest dep"
    [ManifestDep "hlwin" (DepLocalPath "..\\hllibs\\hlwin") False]
    (mfDeps mf)

  let makeCrlf = ".PHONY: all test\r\nall:\r\n\t@echo build\r\ntest:\r\n\t@echo ok\r\n"
  assertBool "CRLF Makefile test target" (hasMakeTestTarget makeCrlf)
  assertBool "CRLF Makefile ignores assignment" (not (hasMakeTestTarget "test := 1\r\nall:\r\n\t@echo x\r\n"))

  let clCrlf =
        "# Changelog\r\n\r\n## [Unreleased]\r\n\r\n### Added\r\n- Windows support\r\n\r\n## [0.1.0]\r\n- Init\r\n"
      clEmptyCrlf = "# Changelog\r\n\r\n## [Unreleased]\r\n\r\n##\r\n- Outside\r\n"
  assertEq "CRLF changelog populated" (ChangelogUnreleasedOk 1) (parseChangelog clCrlf)
  assertEq "CRLF changelog empty before bare ##" ChangelogUnreleasedEmpty (parseChangelog clEmptyCrlf)

  let confCrlf = "jobs = 8\r\ntimeout = 60\r\nskip = hllibs\\hlwin, legacy\r\n[skip]\r\nwin\\sub\r\n"
      cfg = parseWorkspaceConfig confCrlf
  assertEq "CRLF config jobs" (Just 8) (wcJobs cfg)
  assertEq "CRLF config timeout" (Just 60) (wcTimeout cfg)
  assertEq "CRLF config normalized skips" ["hllibs/hlwin", "legacy", "win/sub"] (wcSkip cfg)

  let gitCrlf =
        "# branch.oid fedcba9876543210fedcba9876543210fedcba98\r\n"
          <> "# branch.head testing\r\n"
          <> "# branch.ab +2 -0\r\n"
          <> "1 M. N... 100644 100644 100644 a b src/main.hs\r\n"
          <> "? temp.txt\r\n"
      gi = parsePorcelainV2 gitCrlf
  assertEq "CRLF porcelain branch" "testing" (giBranch gi)
  assertEq "CRLF porcelain head" (Just "fedcba9") (giHeadShort gi)
  assertEq "CRLF porcelain ahead" (Just 2) (giAhead gi)
  assertEq "CRLF porcelain behind" (Just 0) (giBehind gi)
  assertEq "CRLF porcelain dirty" (DirtyCounts 1 0 1) (giDirty gi)
  assertEq "CRLF describe" (Just ("v0.2.0", 3)) (parseDescribeLong "v0.2.0-3-g1234abc\r\n")
  assertEq "CRLF log" (Just (1700000123, "3 hours ago")) (parseLastCommitLine "1700000123\t3 hours ago\r\n")

testCrossOsPaths :: IO (Either Text ())
testCrossOsPaths = pure $ do
  assertEq "POSIX base + backslash rel"
    "/ws/hllibs/hlwin"
    (resolveLexicalPath "/ws/app" "..\\hllibs\\hlwin")
  assertEq "Windows drive base + forward rel"
    "C:/ws/hllibs/hlwin"
    (resolveLexicalPath "C:\\ws\\app" "../hllibs/hlwin")
  assertEq "Windows lowercase drive + backslash rel"
    "C:/ws/hllibs/hlwin"
    (resolveLexicalPath "c:\\ws\\app" "..\\hllibs\\hlwin")
  assertEq "Windows drive root clamping"
    "C:/other"
    (resolveLexicalPath "C:\\ws" "../../other")
  assertEq "Windows drive root self"
    "C:/"
    (resolveLexicalPath "C:\\ws" "..")
  assertEq "Windows extended-length prefix"
    "D:/repos/hllibs/hlwin"
    (resolveLexicalPath "\\\\?\\D:\\repos\\app" "../hllibs/hlwin")
  assertEq "Windows UNC path resolution"
    "//filesrv/share/hllibs/hlwin"
    (resolveLexicalPath "\\\\filesrv\\share\\app" "../hllibs/hlwin")
  assertEq "Relative mixed slashes"
    "a/c/d"
    (resolveLexicalPath "a\\b" "..\\c/d")
  assertEq "toDisplayPath normalizes backslashes"
    "C:/ws/hllibs/hlwin"
    (toDisplayPath "C:\\ws\\hllibs\\hlwin")
  assertEq "normalizeRepoId normalizes backslashes and trailing slash"
    "hllibs/hlwin"
    (normalizeRepoId "hllibs\\hlwin\\")
  assertEq "sanitizeRepoId strips backslashes and colons"
    "hllibs__hlwin_1"
    (sanitizeRepoId "hllibs\\hlwin:1")
  let winLib = mkDummyRepo "hllibs/hlwin" "C:\\ws\\hllibs\\hlwin" KindHPackage Nothing []
      winApp = mkDummyRepo "app" "C:\\ws\\app" KindHPackage Nothing
                 [ManifestDep "hlwin" (DepLocalPath "../hllibs/hlwin") False]
      g = buildDepGraph False [winLib, winApp]
  assertEq "Windows path graph topo waves"
    (TopoOk [["hllibs/hlwin"], ["app"]])
    (topoWaves g (Set.fromList ["hllibs/hlwin", "app"]))
  assertEq "Selector accepts Windows backslash separator"
    (Right "hllibs/hlwin")
    (resolveRepoSelector [winLib, winApp] "hllibs\\hlwin")

testPlatformMakeAndColor :: IO (Either Text ())
testPlatformMakeAndColor = pure $ do
  assertEq "FreeBSD prefers gmake when present"
    "gmake"
    (selectMakeCommand "freebsd" (`elem` ["gmake", "make"]))
  assertEq "FreeBSD falls back to make when gmake absent"
    "make"
    (selectMakeCommand "freebsd" (== "make"))
  assertEq "Linux prefers make"
    "make"
    (selectMakeCommand "linux" (`elem` ["make", "gmake"]))
  assertEq "Linux falls back to gmake"
    "gmake"
    (selectMakeCommand "linux" (== "gmake"))
  assertEq "macOS prefers make"
    "make"
    (selectMakeCommand "darwin" (`elem` ["make", "gmake"]))
  assertEq "Windows prefers make when installed"
    "make"
    (selectMakeCommand "mingw32" (`elem` ["make", "mingw32-make"]))
  assertEq "Windows uses mingw32-make when make absent"
    "mingw32-make"
    (selectMakeCommand "mingw32" (== "mingw32-make"))
  assertEq "Windows falls back to gmake when make and mingw32-make absent"
    "gmake"
    (selectMakeCommand "mingw32" (== "gmake"))
  assertEq "Fallback defaults to make when none installed"
    "make"
    (selectMakeCommand "mingw32" (const False))

  let dummyMakeRepo = mkDummyRepo "demo" "/ws/demo" KindHPackage Nothing []
  assertEq "selectTestCommandWith gmake"
    (Just ("gmake", ["test"], "gmake test"))
    (selectTestCommandWith "gmake" dummyMakeRepo)
  assertEq "selectTestCommandWith mingw32-make"
    (Just ("mingw32-make", ["test"], "mingw32-make test"))
    (selectTestCommandWith "mingw32-make" dummyMakeRepo)

  assertEq "color enabled on TTY without NO_COLOR or dumb TERM"
    True
    (shouldUseColor False Nothing (Just "xterm-256color") True)
  assertEq "color disabled by --no-color"
    False
    (shouldUseColor True Nothing (Just "xterm-256color") True)
  assertEq "color disabled by non-empty NO_COLOR"
    False
    (shouldUseColor False (Just "1") (Just "xterm-256color") True)
  assertEq "empty NO_COLOR does not disable color"
    True
    (shouldUseColor False (Just "") (Just "xterm-256color") True)
  assertEq "color disabled by TERM=dumb"
    False
    (shouldUseColor False Nothing (Just "dumb") True)
  assertEq "color disabled by TERM=DUMB"
    False
    (shouldUseColor False Nothing (Just "DUMB") True)
  assertEq "color disabled when stdout is not a TTY"
    False
    (shouldUseColor False Nothing (Just "xterm-256color") False)

-- ---------------------------------------------------------------------------
-- Temp-workspace integration tests
-- ---------------------------------------------------------------------------

integrationTests :: [TestCase]
integrationTests =
  [ TestCase "integration: discovery, doctor hygiene, and parallel runner" testIntegrationWorkspace
  , TestCase "integration: streaming command output, wave streaming, and timeout teardown" testIntegrationStreaming
  , TestCase "integration: polyglot workspace, manual deps, custom commands, and doctor tools" testIntegrationPolyglot
  ]

withTempWorkspace :: (FilePath -> IO a) -> IO a
withTempWorkspace action = do
  tmpBase <- getTemporaryDirectory
  stamp   <- getMonotonicTimeNSec
  let dir = tmpBase </> ("ripple-selftest-" <> show stamp)
  bracket
    (createDirectoryIfMissing True dir >> pure dir)
    (\d -> removeDirectoryRecursive d)
    action

initGitRepo :: FilePath -> String -> IO ()
initGitRepo dir branchName = do
  runGitChecked dir ["init", "-b", branchName]
  runGitChecked dir ["config", "user.name", "Test Runner"]
  runGitChecked dir ["config", "user.email", "test@example.com"]
  runGitChecked dir ["config", "commit.gpgsign", "false"]
  runGitChecked dir ["config", "tag.gpgsign", "false"]
  runGitChecked dir ["add", "."]
  runGitChecked dir ["commit", "--no-gpg-sign", "-m", "initial commit"]

runGitChecked :: FilePath -> [String] -> IO ()
runGitChecked dir args = do
  let cp = (proc "git" args) { cwd = Just dir }
  (code, out, err) <- readCreateProcessWithExitCode cp ""
  case code of
    ExitSuccess -> pure ()
    ExitFailure c ->
      ioError (userError ("git " <> unwords args <> " failed (" <> show c <> "): " <> out <> err))

testIntegrationWorkspace :: IO (Either Text ())
testIntegrationWorkspace = withTempWorkspace $ \ws -> do
  -- 1. Monorepo with two nested H packages (lib_a passes, lib_b depends on lib_a and passes)
  let monoDir = ws </> "mylibs"
      libADir = monoDir </> "lib_a"
      libBDir = monoDir </> "lib_b"
  createDirectoryIfMissing True (libADir </> "src")
  createDirectoryIfMissing True (libBDir </> "src")
  TIO.writeFile (monoDir </> "h.toml") "[package]\nname = \"mylibs\"\nversion = \"0.1.0\"\n"
  TIO.writeFile (monoDir </> "CHANGELOG.md") "# Changelog\n\n## [Unreleased]\n- Added lib_a and lib_b\n"
  TIO.writeFile (libADir </> "h.toml") "[package]\nname = \"lib_a\"\nversion = \"0.1.0\"\nentry = \"src/lib.hln\"\n"
  TIO.writeFile (libADir </> "src" </> "lib.hln") "// ok\n"
  TIO.writeFile (libADir </> "Makefile") "test:\n\t@echo lib_a_ok\n"
  TIO.writeFile (libBDir </> "h.toml") "[package]\nname = \"lib_b\"\nversion = \"0.1.0\"\nentry = \"src/lib.hln\"\n\n[dependencies]\nlib_a = \"../lib_a\"\n"
  TIO.writeFile (libBDir </> "src" </> "lib.hln") "// ok\n"
  TIO.writeFile (libBDir </> "Makefile") "test:\n\t@echo lib_b_ok\n"
  initGitRepo monoDir "main"
  runGitChecked monoDir ["tag", "v0.1.0"]

  -- 2. Downstream repo with failing test + broken local path dep + changelog drift on testing branch
  let appFailDir = ws </> "app_fail"
  createDirectoryIfMissing True (appFailDir </> "src")
  TIO.writeFile (appFailDir </> "h.toml") $ T.unlines
    [ "[package]"
    , "name = \"app_fail\""
    , "version = \"0.1.0\""
    , "entry = \"src/main.hln\""
    , ""
    , "[dependencies]"
    , "lib_b = \"../mylibs/lib_b\""
    , "missing_dep = \"../does_not_exist\""
    ]
  TIO.writeFile (appFailDir </> "src" </> "main.hln") "// ok\n"
  TIO.writeFile (appFailDir </> "CHANGELOG.md") "# Changelog\n\n## [Unreleased]\n\n## [0.1.0]\n- Initial\n"
  TIO.writeFile (appFailDir </> "Makefile") failTestMakefileRecipe
  initGitRepo appFailDir "testing"
  -- Dirty file on non-main branch triggers changelog drift
  TIO.writeFile (appFailDir </> "dirty.txt") "untracked\n"

  -- 3. Repo depending on app_fail (should be skipped when app_fail fails!)
  let appDownDir = ws </> "app_downstream"
  createDirectoryIfMissing True (appDownDir </> "src")
  TIO.writeFile (appDownDir </> "h.toml") $ T.unlines
    [ "[package]"
    , "name = \"app_downstream\""
    , "version = \"0.1.0\""
    , "entry = \"src/main.hln\""
    , ""
    , "[dependencies]"
    , "app_fail = \"../app_fail\""
    ]
  TIO.writeFile (appDownDir </> "src" </> "main.hln") "// ok\n"
  TIO.writeFile (appDownDir </> "Makefile") "test:\n\t@echo should_not_run\n"
  initGitRepo appDownDir "main"

  -- 4. Repo with slow test (for timeout test) + detached HEAD (for doctor)
  let slowDir = ws </> "slow_repo"
  createDirectoryIfMissing True (slowDir </> "src")
  TIO.writeFile (slowDir </> "h.toml") "name = \"slow_repo\"\nentry = \"src/main.hln\"\n"
  TIO.writeFile (slowDir </> "src" </> "main.hln") "// ok\n"
  TIO.writeFile (slowDir </> "Makefile") slowTestMakefileRecipe
  initGitRepo slowDir "main"
  runGitChecked slowDir ["checkout", "--detach", "HEAD"]

  -- 4b. Repo with slow test granted a per-repo timeout override via .ripple.conf
  let slowOverrideDir = ws </> "slow_override_repo"
  createDirectoryIfMissing True (slowOverrideDir </> "src")
  TIO.writeFile (slowOverrideDir </> "h.toml") "name = \"slow_override_repo\"\nentry = \"src/main.hln\"\n"
  TIO.writeFile (slowOverrideDir </> "src" </> "main.hln") "// ok\n"
  TIO.writeFile (slowOverrideDir </> "Makefile") slowTestMakefileRecipe
  initGitRepo slowOverrideDir "main"

  TIO.writeFile (ws </> ".ripple.conf") "[timeout]\nslow_override_repo = 15\n"

  -- 5. Repo with h.toml + tests/ (no Makefile) -> selects `hlc test tests/`
  let hlcAutoDir = ws </> "hlc_auto"
  createDirectoryIfMissing True (hlcAutoDir </> "tests")
  TIO.writeFile (hlcAutoDir </> "h.toml") "name = \"hlc_auto\"\n"
  initGitRepo hlcAutoDir "main"

  -- Discovery checks
  (repos, cfg) <- discoverWorkspace ws
  let byId = Map.fromList [ (riId r, r) | r <- repos ]
      logDir = ws </> "logs"

  -- Doctor audit checks
  issues <- auditWorkspace repos
  let codes = Set.fromList (map diCode issues)

  -- Graph & runner checks
  let graph = buildDepGraph False repos
      runSet = Set.fromList ["mylibs/lib_a", "mylibs/lib_b", "app_fail", "app_downstream"]
      topoRes = topoWaves graph runSet

  case topoRes of
    TopoCycle cyc -> pure (Left ("unexpected cycle: " <> T.pack (show cyc)))
    TopoOk waves -> do
      -- Dry-run check
      let dryOpts = defaultRunnerOpts { roJobs = 2, roDryRun = True }
      dryResults <- runTestWaves dryOpts graph waves Map.empty (\_ -> pure ())
      let dryOk = all (\r -> rrStatus r == StatusDryRun) dryResults

      -- Real execution: pass, pass, fail + log, upstream skip
      let realOpts = defaultRunnerOpts { roJobs = 2, roTimeoutSec = 10, roKeepLogs = Just logDir }
      realResults <- runTestWaves realOpts graph waves Map.empty (\_ -> pure ())
      let resMap = Map.fromList [ (rrRepoId r, r) | r <- realResults ]
      logExists <- doesFileExist (logDir </> "app_fail.log")

      -- Timeout check: slow_repo times out at 1s while slow_override_repo passes via per-repo override
      let toOpts = defaultRunnerOpts
            { roJobs         = 2
            , roTimeoutSec   = 1
            , roRepoTimeouts = wcRepoTimeouts cfg
            }
      toResults <- runTestWaves toOpts graph [["slow_repo", "slow_override_repo"]] Map.empty (\_ -> pure ())
      let toMap = Map.fromList [ (rrRepoId r, rrStatus r) | r <- toResults ]

      -- Fail-fast check: app_fail in wave 0 should abort mylibs/lib_a in wave 1
      let ffOpts = defaultRunnerOpts { roJobs = 1, roFailFast = True }
      ffResults <- runTestWaves ffOpts graph [["app_fail"], ["mylibs/lib_a"]] Map.empty (\_ -> pure ())
      let ffMap = Map.fromList [ (rrRepoId r, rrStatus r) | r <- ffResults ]

      let checks = do
            assertBool "discovered mylibs monorepo" (fmap riKind (Map.lookup "mylibs" byId) == Just KindHMonorepo)
            assertBool "discovered nested lib_a" (Map.member "mylibs/lib_a" byId)
            assertBool "discovered nested lib_b" (Map.member "mylibs/lib_b" byId)
            assertEq "hlc_auto test plan" (Just (RunHlcTest "tests/")) (riTestPlan <$> Map.lookup "hlc_auto" byId)
            assertEq "app_fail changelog drift" (Just True) (riChangelogDrift <$> Map.lookup "app_fail" byId)
            assertEq "mylibs latest tag" (Just (Just "v0.1.0")) ((giLatestTag . riGit) <$> Map.lookup "mylibs" byId)
            assertBool "doctor detects BROKEN_DEP" (Set.member "BROKEN_DEP" codes)
            assertBool "doctor detects CHANGELOG_DRIFT" (Set.member "CHANGELOG_DRIFT" codes)
            assertBool "doctor detects DETACHED_HEAD" (Set.member "DETACHED_HEAD" codes)
            assertEq "topological waves"
              [["mylibs/lib_a"], ["mylibs/lib_b"], ["app_fail"], ["app_downstream"]]
              waves
            assertBool "dry-run returns StatusDryRun for all runnable repos" dryOk
            assertEq "lib_a passed" (Just StatusPass) (rrStatus <$> Map.lookup "mylibs/lib_a" resMap)
            assertEq "lib_b passed" (Just StatusPass) (rrStatus <$> Map.lookup "mylibs/lib_b" resMap)
            assertEq "app_fail failed with exit 2" (Just (StatusFail 2)) (rrStatus <$> Map.lookup "app_fail" resMap)
            assertBool "app_fail stderr captured"
              (maybe False (T.isInfixOf "failing_stderr" . rrOutput) (Map.lookup "app_fail" resMap))
            assertBool "keep-logs wrote app_fail.log" logExists
            case rrStatus <$> Map.lookup "app_downstream" resMap of
              Just (StatusSkipped msg) ->
                assertBool "app_downstream skipped due to upstream" (T.isInfixOf "app_fail" msg)
              other -> Left ("expected app_downstream skipped, got " <> T.pack (show other))
            assertEq "discovered .ripple.conf repo timeouts"
              (Map.singleton "slow_override_repo" 15)
              (wcRepoTimeouts cfg)
            assertEq "slow_repo timed out at 1s" (Just StatusTimeout) (Map.lookup "slow_repo" toMap)
            assertEq "slow_override_repo passed via per-repo timeout override"
              (Just StatusPass)
              (Map.lookup "slow_override_repo" toMap)
            case Map.lookup "mylibs/lib_a" ffMap of
              Just (StatusSkipped msg) ->
                assertBool "fail-fast aborted wave 1" (T.isInfixOf "fail-fast" msg)
              other -> Left ("expected fail-fast skip, got " <> T.pack (show other))
      when (null repos) $ pure ()
      pure checks

testIntegrationStreaming :: IO (Either Text ())
testIntegrationStreaming = withTempWorkspace $ \ws -> do
  let repoADir = ws </> "stream_a"
      repoBDir = ws </> "stream_b"
      slowDir  = ws </> "stream_slow"
  createDirectoryIfMissing True (repoADir </> "src")
  createDirectoryIfMissing True (repoBDir </> "src")
  createDirectoryIfMissing True (slowDir </> "src")

  TIO.writeFile (repoADir </> "h.toml") "[package]\nname = \"stream_a\"\nversion = \"0.1.0\"\nentry = \"src/lib.hln\"\n"
  TIO.writeFile (repoADir </> "src" </> "lib.hln") "// ok\n"
  TIO.writeFile (repoADir </> "Makefile") "test:\n\t@echo alpha_1\n\t@echo alpha_2\n\t@echo alpha_3\n"
  initGitRepo repoADir "main"

  TIO.writeFile (repoBDir </> "h.toml") $ T.unlines
    [ "[package]"
    , "name = \"stream_b\""
    , "version = \"0.1.0\""
    , "entry = \"src/lib.hln\""
    , ""
    , "[dependencies]"
    , "stream_a = \"../stream_a\""
    ]
  TIO.writeFile (repoBDir </> "src" </> "lib.hln") "// ok\n"
  TIO.writeFile (repoBDir </> "Makefile") "test:\n\t@echo beta_1\n\t@echo beta_2\n"
  initGitRepo repoBDir "main"

  TIO.writeFile (slowDir </> "h.toml") "name = \"stream_slow\"\nentry = \"src/lib.hln\"\n"
  TIO.writeFile (slowDir </> "src" </> "lib.hln") "// ok\n"
  TIO.writeFile (slowDir </> "Makefile") slowTestMakefileRecipe
  initGitRepo slowDir "main"

  makeExe <- resolveMakeCommand

  -- Direct runCommandWithTimeoutStreaming: ordered lines + full combined capture
  directLinesRef <- newIORef []
  (directStatus, _directDur, directCombined) <-
    runCommandWithTimeoutStreaming repoADir makeExe ["test"] 10
      (Just (\line -> modifyIORef' directLinesRef (line :)))
  directLines <- reverse <$> readIORef directLinesRef

  -- Direct runCommandWithTimeoutStreaming timeout teardown
  (directToStatus, _directToDur, _directToOut) <-
    runCommandWithTimeoutStreaming slowDir makeExe ["test"] 1 (Just (\_ -> pure ()))

  -- Wave-based runTestWavesStreaming
  (repos, _cfg) <- discoverWorkspace ws
  let graph = buildDepGraph False repos
      streamOpts = defaultRunnerOpts { roJobs = 2, roTimeoutSec = 10, roStream = True }
  startsRef <- newIORef []
  waveLinesRef <- newIORef []
  doneRef <- newIORef []
  waveResults <- runTestWavesStreaming
    streamOpts
    graph
    [["stream_a"], ["stream_b"]]
    Map.empty
    (\w rid cmd -> modifyIORef' startsRef ((w, rid, cmd) :))
    (\rid line -> modifyIORef' waveLinesRef ((rid, line) :))
    (\res -> modifyIORef' doneRef (res :))
  starts <- reverse <$> readIORef startsRef
  waveLines <- reverse <$> readIORef waveLinesRef
  doneResults <- reverse <$> readIORef doneRef
  let waveMap = Map.fromList [ (rrRepoId r, r) | r <- waveResults ]

  -- Wave-based streaming timeout teardown
  toStartsRef <- newIORef []
  let waveToOpts = defaultRunnerOpts { roJobs = 1, roTimeoutSec = 1, roStream = True }
  waveToResults <- runTestWavesStreaming
    waveToOpts
    graph
    [["stream_slow"]]
    Map.empty
    (\w rid _ -> modifyIORef' toStartsRef ((w, rid) :))
    (\_ _ -> pure ())
    (\_ -> pure ())
  toStarts <- reverse <$> readIORef toStartsRef

  pure $ do
    assertEq "direct streaming status" StatusPass directStatus
    assertEq "direct streamed payload lines in order"
      ["alpha_1", "alpha_2", "alpha_3"]
      (filter (T.isPrefixOf "alpha_") directLines)
    assertEq "direct streamed lines match combined output"
      (splitLines directCombined)
      directLines
    assertBool "direct combined captures alpha_1" (T.isInfixOf "alpha_1" directCombined)
    assertBool "direct combined captures alpha_3" (T.isInfixOf "alpha_3" directCombined)
    assertEq "direct streaming timeout status" StatusTimeout directToStatus
    assertEq "wave start events"
      [(0, "stream_a"), (1, "stream_b")]
      [ (w, rid) | (w, rid, _) <- starts ]
    assertEq "wave streamed payload lines in order"
      [ ("stream_a", "alpha_1")
      , ("stream_a", "alpha_2")
      , ("stream_a", "alpha_3")
      , ("stream_b", "beta_1")
      , ("stream_b", "beta_2")
      ]
      [ (rid, l) | (rid, l) <- waveLines, T.isPrefixOf "alpha_" l || T.isPrefixOf "beta_" l ]
    assertEq "wave completion results count" 2 (length doneResults)
    assertEq "stream_a status" (Just StatusPass) (rrStatus <$> Map.lookup "stream_a" waveMap)
    assertEq "stream_b status" (Just StatusPass) (rrStatus <$> Map.lookup "stream_b" waveMap)
    assertBool "stream_a rrOutput preserved"
      (maybe False (\r -> T.isInfixOf "alpha_1" (rrOutput r) && T.isInfixOf "alpha_3" (rrOutput r)) (Map.lookup "stream_a" waveMap))
    assertBool "stream_b rrOutput preserved"
      (maybe False (\r -> T.isInfixOf "beta_1" (rrOutput r) && T.isInfixOf "beta_2" (rrOutput r)) (Map.lookup "stream_b" waveMap))
    assertEq "wave timeout start recorded" [(0, "stream_slow")] toStarts
    assertEq "wave timeout status" [StatusTimeout] (map rrStatus waveToResults)

testIntegrationPolyglot :: IO (Either Text ())
testIntegrationPolyglot = withTempWorkspace $ \ws -> do
  -- Rust crates: crate_app -> crate_core
  let rsCore = ws </> "crate_core"
      rsApp  = ws </> "crate_app"
  createDirectoryIfMissing True rsCore
  createDirectoryIfMissing True rsApp
  TIO.writeFile (rsCore </> "Cargo.toml") "[package]\nname = \"crate_core\"\nversion = \"0.1.0\"\n"
  TIO.writeFile (rsApp </> "Cargo.toml") $ T.unlines
    [ "[package]"
    , "name = \"crate_app\""
    , "version = \"0.1.0\""
    , "[dependencies]"
    , "crate_core = { path = \"../crate_core\" }"
    ]

  -- Go modules: go_app -> go_lib, plus nested non-H package go_app/sub_node
  let goLib   = ws </> "go_lib"
      goApp   = ws </> "go_app"
      subNode = goApp </> "sub_node"
  createDirectoryIfMissing True goLib
  createDirectoryIfMissing True subNode
  TIO.writeFile (goLib </> "go.mod") "module example.com/org/go_lib\n"
  TIO.writeFile (goApp </> "go.mod") "module example.com/org/go_app\nreplace example.com/org/go_lib => ../go_lib\n"
  TIO.writeFile (subNode </> "package.json") "{\"name\":\"sub-node\",\"scripts\":{\"test\":\"node --test\"}}"

  -- Node packages: real test script vs default npm stub
  let webReal = ws </> "web_real"
      webStub = ws </> "web_stub"
  createDirectoryIfMissing True webReal
  createDirectoryIfMissing True webStub
  TIO.writeFile (webReal </> "package.json") "{\"name\":\"web-real\",\"scripts\":{\"test\":\"node --test\"}}"
  TIO.writeFile (webStub </> "package.json") "{\"name\":\"web-stub\",\"scripts\":{\"test\":\"echo \\\"Error: no test specified\\\" && exit 1\"}}"

  -- Python package with tests/
  let pyPkg = ws </> "py_pkg"
  createDirectoryIfMissing True (pyPkg </> "tests")
  TIO.writeFile (pyPkg </> "pyproject.toml") "[project]\nname = \"py_pkg\"\nversion = \"0.1.0\"\n"

  -- Haskell package with test-suite
  let hsPkg = ws </> "hs_pkg"
  createDirectoryIfMissing True hsPkg
  TIO.writeFile (hsPkg </> "hs-pkg.cabal") "name: hs-pkg\nversion: 0.1.0\n\ntest-suite spec\n  type: exitcode-stdio-1.0\n"

  -- Zig package with build.zig + build.zig.zon
  let zigPkg = ws </> "zig_pkg"
  createDirectoryIfMissing True zigPkg
  TIO.writeFile (zigPkg </> "build.zig") "// zig build\n"
  TIO.writeFile (zigPkg </> "build.zig.zon") ".{ .name = .zig_pkg, .version = \"0.1.0\" }\n"

  -- Ignored directory
  let ignoredDir = ws </> "ignored_dir"
  createDirectoryIfMissing True ignoredDir
  TIO.writeFile (ignoredDir </> "Cargo.toml") "[package]\nname = \"ignored\"\n"

  -- Manual upstream (dirty non-main + empty changelog, no test target) and downstream
  let manUp   = ws </> "manual_upstream"
      manDown = ws </> "manual_downstream"
  createDirectoryIfMissing True manUp
  createDirectoryIfMissing True manDown
  TIO.writeFile (manUp </> "CHANGELOG.md") "# Changelog\n\n## [Unreleased]\n\n## [0.1.0]\n- Init\n"
  initGitRepo manUp "testing"
  TIO.writeFile (manUp </> "dirty.txt") "x\n"
  TIO.writeFile (manDown </> "README.txt") "custom repo\n"
  initGitRepo manDown "main"

  -- .ripple.conf: manual [deps], custom [commands], ignore, check_changelog = false
  TIO.writeFile (ws </> ".ripple.conf") $ T.unlines
    [ "check_changelog = false"
    , "ignore = ignored_dir"
    , ""
    , "[deps]"
    , "manual_downstream = manual_upstream"
    , ""
    , "[commands]"
    , "manual_downstream = git log -1 \"--format=msg: %s\""
    ]

  (repos, cfg) <- discoverWorkspace ws
  let byId = Map.fromList [ (riId r, r) | r <- repos ]
      manualDeps = resolveConfigDeps cfg repos
      graph = buildDepGraphWith False manualDeps repos
      resolvedCmds = resolveConfigCommands cfg repos
      cmdMap = Map.fromList
        [ (rid, (exe, args, formatCommandLabel exe args))
        | (rid, rawCmd) <- Map.toList resolvedCmds
        , Just (exe, args) <- [splitCommandLine rawCmd]
        ]

  -- Check manual cycle detection
  let cycleCfg = cfg { wcRepoDeps = Map.fromList [("manual_upstream", ["manual_downstream"]), ("manual_downstream", ["manual_upstream"])] }
  cycleIssues <- auditWorkspaceWith cycleCfg repos

  -- Check changelog drift suppressed with check_changelog = false
  cleanIssues <- auditWorkspaceWith cfg repos

  -- Check nested = false hides sub_node
  TIO.writeFile (ws </> ".ripple.conf") $ T.unlines
    [ "check_changelog = false"
    , "nested = false"
    , "ignore = ignored_dir"
    ]
  (noNestedRepos, _) <- discoverWorkspace ws
  let noNestedIds = Set.fromList (map riId noNestedRepos)

  -- Check execution of custom command on SkipNoTestTarget repo + manual wave order
  let runSet = Set.fromList ["crate_core", "crate_app", "go_lib", "go_app", "manual_upstream", "manual_downstream"]
      topoRes = topoWaves graph runSet
  case topoRes of
    TopoCycle cyc -> pure (Left ("unexpected polyglot cycle: " <> T.pack (show cyc)))
    TopoOk waves -> do
      let customOpts = defaultRunnerOpts { roJobs = 2, roTimeoutSec = 10, roRepoCommands = cmdMap }
      runRes <- runTestWavesStreaming customOpts graph [["manual_upstream"], ["manual_downstream"]]
        Map.empty (\_ _ _ -> pure ()) (\_ _ -> pure ()) (\_ -> pure ())
      let resMap = Map.fromList [ (rrRepoId r, r) | r <- runRes ]

      -- Check doctor tool selection (polyglot without H vs with H vs explicit tools)
      let polyCfgWithTool = cfg { wcRepoCommands = Map.insert "web_stub" "custom-runner --flag" (wcRepoCommands cfg) }
          polyTools = selectDoctorTools polyCfgWithTool repos "make"
          hRepo = mkDummyRepo "h_pkg" (ws </> "h_pkg") KindHPackage Nothing []
          hTools = selectDoctorTools defaultWorkspaceConfig [hRepo] "make"
          explicitTools = selectDoctorTools (cfg { wcTools = ["git", "custom-bin"] }) repos "make"

      pure $ do
        assertBool "ignored_dir excluded" (not (Map.member "ignored_dir" byId))
        assertEq "crate_core kind" (Just KindRust) (riKind <$> Map.lookup "crate_core" byId)
        assertEq "crate_core manifest" (Just (Just "Cargo.toml")) (riManifestFile <$> Map.lookup "crate_core" byId)
        assertEq "crate_core plan" (Just (RunCommand "cargo" ["test"])) (riTestPlan <$> Map.lookup "crate_core" byId)
        assertEq "go_app stays KindGo despite nested node pkg" (Just KindGo) (riKind <$> Map.lookup "go_app" byId)
        assertBool "go_app/sub_node discovered when nested enabled" (Map.member "go_app/sub_node" byId)
        assertBool "go_app/sub_node hidden when nested = false" (not (Set.member "go_app/sub_node" noNestedIds))
        assertEq "go_app manifest" (Just (Just "go.mod")) (riManifestFile <$> Map.lookup "go_app" byId)
        assertEq "go_app plan" (Just (RunCommand "go" ["test", "./..."])) (riTestPlan <$> Map.lookup "go_app" byId)
        assertEq "web_real plan" (Just (RunCommand "npm" ["test"])) (riTestPlan <$> Map.lookup "web_real" byId)
        assertEq "web_stub plan skipped" (Just SkipNoTestTarget) (riTestPlan <$> Map.lookup "web_stub" byId)
        assertEq "py_pkg kind" (Just KindPython) (riKind <$> Map.lookup "py_pkg" byId)
        assertEq "py_pkg manifest" (Just (Just "pyproject.toml")) (riManifestFile <$> Map.lookup "py_pkg" byId)
        assertEq "py_pkg plan" (Just (RunCommand "pytest" [])) (riTestPlan <$> Map.lookup "py_pkg" byId)
        assertEq "hs_pkg kind" (Just KindHaskell) (riKind <$> Map.lookup "hs_pkg" byId)
        assertEq "hs_pkg manifest" (Just (Just "hs-pkg.cabal")) (riManifestFile <$> Map.lookup "hs_pkg" byId)
        assertEq "hs_pkg plan" (Just (RunCommand "cabal" ["test"])) (riTestPlan <$> Map.lookup "hs_pkg" byId)
        assertEq "zig_pkg kind" (Just KindZig) (riKind <$> Map.lookup "zig_pkg" byId)
        assertEq "zig_pkg manifest" (Just (Just "build.zig.zon")) (riManifestFile <$> Map.lookup "zig_pkg" byId)
        assertEq "zig_pkg plan" (Just (RunCommand "zig" ["build", "test"])) (riTestPlan <$> Map.lookup "zig_pkg" byId)
        assertEq "manual_upstream changelog state still parsed"
          (Just ChangelogUnreleasedEmpty)
          (riChangelog <$> Map.lookup "manual_upstream" byId)
        assertEq "manual_upstream drift suppressed"
          (Just False)
          (riChangelogDrift <$> Map.lookup "manual_upstream" byId)
        assertBool "doctor suppresses CHANGELOG_DRIFT when check_changelog = false"
          (all (\i -> diCode i /= "CHANGELOG_DRIFT") cleanIssues)
        assertBool "doctor detects manual [deps] DEP_CYCLE"
          (any (\i -> diCode i == "DEP_CYCLE") cycleIssues)
        assertEq "polyglot topological waves"
          [["crate_core", "go_lib", "manual_upstream"], ["crate_app", "go_app", "manual_downstream"]]
          waves
        assertEq "manual_downstream custom command ran and passed"
          (Just StatusPass)
          (rrStatus <$> Map.lookup "manual_downstream" resMap)
        assertBool "manual_downstream custom command quoted arg output"
          (maybe False (T.isInfixOf "msg: initial commit" . rrOutput) (Map.lookup "manual_downstream" resMap))
        assertBool "manual_upstream stayed skipped without command"
          (case rrStatus <$> Map.lookup "manual_upstream" resMap of
             Just (StatusSkipped _) -> True
             _                      -> False)
        assertBool "polyglot doctor omits H tools"
          (all (`notElem` polyTools) ["hlc", "hlpkg", "hvc"])
        assertBool "polyglot doctor includes ecosystem tools and custom cmd exec"
          (all (`elem` polyTools) ["git", "cargo", "go", "npm", "pytest", "cabal", "zig", "custom-runner"])
        assertEq "polyglot doctor deduplicates git"
          1
          (length (filter (== "git") polyTools))
        assertBool "H workspace doctor includes H tools"
          (all (`elem` hTools) ["git", "hlc", "hlpkg", "hvc"])
        assertEq "explicit tools overrides auto-detection"
          ["git", "custom-bin"]
          explicitTools
