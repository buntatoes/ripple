{-# LANGUAGE OverloadedStrings #-}

-- | Unit and temporary-workspace integration test suite invoked by
-- @ripple self-test@.
module Ripple.Tests
  ( runSelfTests
  ) where

import Control.Exception (bracket)
import Control.Monad (when)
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
  , buildDepGraph
  , downstreamOf
  , renderDot
  , resolveLexicalPath
  , resolveRepoSelector
  , topoWaves
  )
import Ripple.Manifest
  ( hasMakeTestTarget
  , parseChangelog
  , parseHManifest
  , parseWorkspaceConfig
  , stripTomlComment
  )
import Ripple.Platform
  ( failTestMakefileRecipe
  , normalizeRepoId
  , selectMakeCommand
  , shouldUseColor
  , slowTestMakefileRecipe
  , toDisplayPath
  )
import Ripple.Render (JVal (..), encodeJson)
import Ripple.Runner (runTestWaves, sanitizeRepoId, selectTestCommandWith)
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
  , TestCase "graph: lexical path resolution and diamond topo waves" testGraphDiamond
  , TestCase "graph: compiler root and downstream closure" testGraphCompilerAndDownstream
  , TestCase "graph: cycle detection (2-node, 3-node, self-loop)" testGraphCycles
  , TestCase "graph: DOT rendering and selector resolution" testGraphDotAndSelector
  , TestCase "render: JSON string escaping" testJsonEscaping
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
        , "name = \"coupe\" # trailing comment"
        , "version = \"0.2.0\""
        , "license = \"MIT#custom\""
        , "entry = \"src/c_abi.hln\""
        ]
      mf = parseHManifest src
  assertEq "stripTomlComment preserves # in string" "a = \"x#y\" " (stripTomlComment "a = \"x#y\" # c")
  assertEq "flat name" (Just "coupe") (mfName mf)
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

mkDummyRepo :: RepoId -> FilePath -> RepoKind -> Maybe RepoId -> [ManifestDep] -> RepoInfo
mkDummyRepo rid path kind mParent deps = RepoInfo
  { riId             = rid
  , riName           = rid
  , riPath           = path
  , riParentRepo     = mParent
  , riIsNested       = maybe False (const True) mParent
  , riKind           = kind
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
      g  = buildDepGraph False [r1, r2, r3]
      dot = renderDot g (Set.fromList ["hlgpu", "hllibs/hlwin"]) (Just "hlgpu")
  assertEq "exact selector beats ambiguous basename" (Right "hlgpu") (resolveRepoSelector [r1, r2, r3] "hlgpu")
  assertEq "unique basename resolves nested pkg" (Right "hllibs/hlwin") (resolveRepoSelector [r1, r2, r3] "hlwin")
  assertBool "DOT header" (T.isInfixOf "digraph ripple {" dot)
  assertBool "DOT node" (T.isInfixOf "\"hlgpu\"" dot)

testJsonEscaping :: IO (Either Text ())
testJsonEscaping = pure $ do
  let j = encodeJson (JObj [("msg", JStr "line1\n\"quoted\"\\ok"), ("n", JInt 42)])
  assertEq "json output" "{\"msg\":\"line1\\n\\\"quoted\\\"\\\\ok\",\"n\":42}" j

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

  -- 5. Repo with h.toml + tests/ (no Makefile) -> selects `hlc test tests/`
  let hlcAutoDir = ws </> "hlc_auto"
  createDirectoryIfMissing True (hlcAutoDir </> "tests")
  TIO.writeFile (hlcAutoDir </> "h.toml") "name = \"hlc_auto\"\n"
  initGitRepo hlcAutoDir "main"

  -- Discovery checks
  (repos, _cfg) <- discoverWorkspace ws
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

      -- Timeout check on slow_repo
      let toOpts = defaultRunnerOpts { roJobs = 1, roTimeoutSec = 1 }
      toResults <- runTestWaves toOpts graph [["slow_repo"]] Map.empty (\_ -> pure ())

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
            assertEq "slow_repo timed out" [StatusTimeout] (map rrStatus toResults)
            case Map.lookup "mylibs/lib_a" ffMap of
              Just (StatusSkipped msg) ->
                assertBool "fail-fast aborted wave 1" (T.isInfixOf "fail-fast" msg)
              other -> Left ("expected fail-fast skip, got " <> T.pack (show other))
      when (null repos) $ pure ()
      pure checks
