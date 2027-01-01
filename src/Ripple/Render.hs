{-# LANGUAGE OverloadedStrings #-}

-- | Terminal table formatting, ANSI styling, and RFC-8259 JSON encoding for
-- status matrices, dependency graphs, test summaries, and doctor reports.
module Ripple.Render
  ( JVal (..)
  , encodeJson
  , encodeJsonPretty
  , renderStatusTable
  , renderStatusJson
  , renderGraphWaves
  , renderGraphCycle
  , renderGraphJson
  , renderStartLine
  , renderStreamLine
  , renderProgressLine
  , renderTestSummary
  , renderTestJson
  , renderDoctorReport
  , renderDoctorJson
  ) where

import Data.Char (ord)
import Data.List (sort)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Numeric (showFFloat, showHex)

import Ripple.Git (compactRelAge)
import Ripple.Platform (formatCommandLabel, hostArch, hostOs, hostPlatformLabel, splitLines, toDisplayPath)
import Ripple.Types

-- ---------------------------------------------------------------------------
-- Minimal RFC-8259 JSON encoder
-- ---------------------------------------------------------------------------

data JVal
  = JNull
  | JBool Bool
  | JInt Int
  | JNum Double
  | JStr Text
  | JArr [JVal]
  | JObj [(Text, JVal)]
  deriving (Eq, Show)

encodeJson :: JVal -> Text
encodeJson JNull      = "null"
encodeJson (JBool b)  = if b then "true" else "false"
encodeJson (JInt n)   = T.pack (show n)
encodeJson (JNum d)
  | isNaN d || isInfinite d = "null"
  | otherwise               = T.pack (showFFloat (Just 4) d "")
encodeJson (JStr s)   = jsonString s
encodeJson (JArr xs)  = "[" <> T.intercalate "," (map encodeJson xs) <> "]"
encodeJson (JObj kvs) =
  "{" <> T.intercalate "," [ jsonString k <> ":" <> encodeJson v | (k, v) <- kvs ] <> "}"

encodeJsonPretty :: JVal -> Text
encodeJsonPretty = go 0
  where
    go :: Int -> JVal -> Text
    go _ JNull      = "null"
    go _ (JBool b)  = if b then "true" else "false"
    go _ (JInt n)   = T.pack (show n)
    go _ (JNum d)
      | isNaN d || isInfinite d = "null"
      | otherwise               = T.pack (showFFloat (Just 4) d "")
    go _ (JStr s)   = jsonString s
    go _ (JArr [])  = "[]"
    go ind (JArr xs) =
      let pad  = T.replicate (ind + 2) " "
          pad0 = T.replicate ind " "
          body = T.intercalate ",\n" [ pad <> go (ind + 2) x | x <- xs ]
      in "[\n" <> body <> "\n" <> pad0 <> "]"
    go _ (JObj [])  = "{}"
    go ind (JObj kvs) =
      let pad  = T.replicate (ind + 2) " "
          pad0 = T.replicate ind " "
          body = T.intercalate ",\n"
                   [ pad <> jsonString k <> ": " <> go (ind + 2) v | (k, v) <- kvs ]
      in "{\n" <> body <> "\n" <> pad0 <> "}"

jsonString :: Text -> Text
jsonString s = "\"" <> T.concatMap escapeChar s <> "\""
  where
    escapeChar :: Char -> Text
    escapeChar '"'  = "\\\""
    escapeChar '\\' = "\\\\"
    escapeChar '\b' = "\\b"
    escapeChar '\f' = "\\f"
    escapeChar '\n' = "\\n"
    escapeChar '\r' = "\\r"
    escapeChar '\t' = "\\t"
    escapeChar c
      | ord c < 0x20 =
          let h = showHex (ord c) ""
          in "\\u" <> T.justifyRight 4 '0' (T.pack h)
      | otherwise = T.singleton c

-- ---------------------------------------------------------------------------
-- ANSI styling and aligned tables
-- ---------------------------------------------------------------------------

data Color
  = CDefault
  | CDim
  | CBold
  | CGreen
  | CYellow
  | CRed
  | CCyan
  | CMagenta
  deriving (Eq, Show)

paint :: Bool -> Color -> Text -> Text
paint False _ t = t
paint True c t =
  case c of
    CDefault -> t
    CDim     -> "\x1b[2m"    <> t <> "\x1b[0m"
    CBold    -> "\x1b[1m"    <> t <> "\x1b[0m"
    CGreen   -> "\x1b[32m"   <> t <> "\x1b[0m"
    CYellow  -> "\x1b[33m"   <> t <> "\x1b[0m"
    CRed     -> "\x1b[1;31m" <> t <> "\x1b[0m"
    CCyan    -> "\x1b[36m"   <> t <> "\x1b[0m"
    CMagenta -> "\x1b[35m"   <> t <> "\x1b[0m"

data Cell = Cell
  { cellText  :: Text
  , cellColor :: Color
  } deriving (Eq, Show)

plain :: Text -> Cell
plain t = Cell t CDefault

colored :: Color -> Text -> Cell
colored c t = Cell t c

renderTable :: Bool -> [Text] -> [[Cell]] -> Text
renderTable useColor headers rows =
  let colCount = length headers
      initWidths = map T.length headers
      widths = foldl' updateWidths initWidths rows
      headerLine = T.intercalate "  "
        [ paint useColor CBold (padRight w h) | (w, h) <- zip widths headers ]
      sepLine = T.intercalate "  "
        [ paint useColor CDim (T.replicate w "-") | w <- widths ]
      bodyLines = map (renderRow widths colCount) rows
  in T.unlines (headerLine : sepLine : bodyLines)
  where
    updateWidths :: [Int] -> [Cell] -> [Int]
    updateWidths ws cs = zipWith (\w c -> max w (T.length (cellText c))) ws cs

    renderRow :: [Int] -> Int -> [Cell] -> Text
    renderRow ws _ cs =
      T.intercalate "  "
        [ paint useColor (cellColor c) (padRight w (cellText c))
        | (w, c) <- zip ws cs
        ]

padRight :: Int -> Text -> Text
padRight w t =
  let len = T.length t
  in if len >= w then t else t <> T.replicate (w - len) " "

-- ---------------------------------------------------------------------------
-- Status rendering
-- ---------------------------------------------------------------------------

renderStatusTable :: Bool -> FilePath -> [RepoInfo] -> Int -> Text
renderStatusTable useColor _root repos hiddenNested =
  let headers =
        [ "Repo"
        , "Kind"
        , "Branch"
        , "Dirty"
        , "Ahead/Behind"
        , "Since Tag"
        , "Changelog"
        , "Last Commit"
        ]
      rows = map repoStatusRow repos
      tableTxt =
        if null repos
          then "No repositories matched the current filters.\n"
          else renderTable useColor headers rows
      dirtyCount = length (filter (isDirty . giDirty . riGit) repos)
      driftCount = length (filter riChangelogDrift repos)
      hCount     = length (filter (isHKind . riKind) repos)
      nestedNote =
        if hiddenNested > 0
          then " | +" <> T.pack (show hiddenNested) <> " nested packages (--nested to list)"
          else ""
      summary = T.concat
        [ "Summary: "
        , T.pack (show (length repos)), " repos ("
        , T.pack (show hCount), " H)"
        , " | dirty: ", T.pack (show dirtyCount)
        , " | changelog drift: ", T.pack (show driftCount)
        , nestedNote
        , "\n"
        ]
  in tableTxt <> summary

repoStatusRow :: RepoInfo -> [Cell]
repoStatusRow r =
  let gi = riGit r
      dc = giDirty gi
      repoCell = colored (if riKind r == KindHCompiler then CMagenta else CDefault) (riId r)
      kindCell = colored (kindColor (riKind r)) (repoKindLabel (riKind r))
      branchCell =
        if not (giIsGitRepo gi)
          then colored CDim "-"
          else if giDetached gi
            then colored CRed (giBranch gi)
            else if isNonMainBranch (giBranch gi)
              then colored CCyan (giBranch gi)
              else plain (giBranch gi)
      dirtyCell =
        if not (giIsGitRepo gi)
          then colored CDim "-"
          else if not (isDirty dc)
            then colored CGreen "clean"
            else colored CYellow (formatDirty dc)
      abCell =
        if not (giIsGitRepo gi)
          then colored CDim "-"
          else formatAheadBehind (giAhead gi) (giBehind gi)
      tagCell = formatSinceTag (giLatestTag gi) (giCommitsSinceTag gi)
      clCell  = formatChangelog (riChangelog r) (riChangelogDrift r)
      ageCell = case giLastCommitRel gi of
                  Nothing  -> colored CDim "-"
                  Just rel -> colored CDim (compactRelAge rel)
  in [repoCell, kindCell, branchCell, dirtyCell, abCell, tagCell, clCell, ageCell]

kindColor :: RepoKind -> Color
kindColor KindHCompiler = CMagenta
kindColor KindHMonorepo = CCyan
kindColor KindHPackage  = CGreen
kindColor KindRust      = CYellow
kindColor KindGo        = CCyan
kindColor KindNode      = CGreen
kindColor KindPython    = CCyan
kindColor KindHaskell   = CMagenta
kindColor KindZig       = CYellow
kindColor KindMake      = CDefault
kindColor KindOther     = CDim

formatDirty :: DirtyCounts -> Text
formatDirty dc =
  let parts =
        [ "+" <> T.pack (show (dcStaged dc))    | dcStaged dc > 0 ]
        ++ [ "~" <> T.pack (show (dcUnstaged dc))  | dcUnstaged dc > 0 ]
        ++ [ "?" <> T.pack (show (dcUntracked dc)) | dcUntracked dc > 0 ]
  in T.intercalate " " parts

formatAheadBehind :: Maybe Int -> Maybe Int -> Cell
formatAheadBehind Nothing Nothing = colored CDim "-"
formatAheadBehind mA mB =
  let a = fromMaybe 0 mA
      b = fromMaybe 0 mB
  in case (a, b) of
       (0, 0) -> colored CGreen "="
       (_, 0) -> colored CCyan ("+" <> T.pack (show a))
       (0, _) -> colored CYellow ("-" <> T.pack (show b))
       (_, _) -> colored CYellow ("+" <> T.pack (show a) <> "/-" <> T.pack (show b))

formatSinceTag :: Maybe Text -> Maybe Int -> Cell
formatSinceTag Nothing _        = colored CDim "-"
formatSinceTag (Just t) Nothing = plain t
formatSinceTag (Just t) (Just 0) = colored CGreen t
formatSinceTag (Just t) (Just n) = colored CCyan (t <> " +" <> T.pack (show n))

formatChangelog :: ChangelogState -> Bool -> Cell
formatChangelog _ True                         = colored CRed "DRIFT"
formatChangelog (ChangelogUnreleasedOk _) _    = colored CGreen "ok"
formatChangelog ChangelogUnreleasedEmpty _     = colored CYellow "empty"
formatChangelog ChangelogNoUnreleased _        = colored CYellow "no-unrel"
formatChangelog ChangelogMissing _             = colored CDim "missing"

renderStatusJson :: FilePath -> [RepoInfo] -> Text
renderStatusJson root repos =
  encodeJsonPretty $ JObj
    [ ("root", JStr (toDisplayPath root))
    , ("count", JInt (length repos))
    , ("repos", JArr (map repoToJson repos))
    ]

repoToJson :: RepoInfo -> JVal
repoToJson r =
  let gi = riGit r
      dc = giDirty gi
  in JObj
       [ ("id", JStr (riId r))
       , ("name", JStr (riName r))
       , ("kind", JStr (repoKindLabel (riKind r)))
       , ("manifest", maybe JNull (JStr . toDisplayPath) (riManifestFile r))
       , ("nested", JBool (riIsNested r))
       , ("parent", maybe JNull JStr (riParentRepo r))
       , ("test_plan", JStr (testPlanLabel (riTestPlan r)))
       , ("changelog", JStr (changelogLabel (riChangelog r)))
       , ("changelog_drift", JBool (riChangelogDrift r))
       , ("git", JObj
           [ ("is_git_repo", JBool (giIsGitRepo gi))
           , ("branch", JStr (giBranch gi))
           , ("detached", JBool (giDetached gi))
           , ("head", maybe JNull JStr (giHeadShort gi))
           , ("dirty", JBool (isDirty dc))
           , ("staged", JInt (dcStaged dc))
           , ("unstaged", JInt (dcUnstaged dc))
           , ("untracked", JInt (dcUntracked dc))
           , ("ahead", maybe JNull JInt (giAhead gi))
           , ("behind", maybe JNull JInt (giBehind gi))
           , ("latest_tag", maybe JNull JStr (giLatestTag gi))
           , ("commits_since_tag", maybe JNull JInt (giCommitsSinceTag gi))
           , ("last_commit", maybe JNull JStr (giLastCommitRel gi))
           , ("last_commit_epoch", maybe JNull JInt (giLastCommitEpoch gi))
           ])
       ]

testPlanLabel :: TestPlan -> Text
testPlanLabel RunMakeTest         = "make test"
testPlanLabel (RunHlcTest dir)    = "hlc test " <> toDisplayPath dir
testPlanLabel (RunCommand exe as) = formatCommandLabel exe as
testPlanLabel SkipNoTestTarget    = "skip"

changelogLabel :: ChangelogState -> Text
changelogLabel ChangelogMissing          = "missing"
changelogLabel ChangelogNoUnreleased     = "no-unreleased"
changelogLabel ChangelogUnreleasedEmpty  = "unreleased-empty"
changelogLabel (ChangelogUnreleasedOk _) = "ok"

-- ---------------------------------------------------------------------------
-- Graph rendering
-- ---------------------------------------------------------------------------

renderGraphWaves :: Bool -> Maybe RepoId -> DepGraph -> [[RepoId]] -> Text
renderGraphWaves useColor mFocus graph waves =
  let total = sum (map length waves)
      header = case mFocus of
        Just focus ->
          paint useColor CBold ("Downstream of " <> focus)
            <> " (" <> T.pack (show total) <> " repos across "
            <> T.pack (show (length waves)) <> " waves)\n"
        Nothing ->
          paint useColor CBold "Workspace dependency graph"
            <> " (" <> T.pack (show total) <> " repos across "
            <> T.pack (show (length waves)) <> " waves)\n"
      waveBlocks = zipWith renderWave [0 :: Int ..] waves
  in if total == 0
       then header <> "  (no repositories)\n"
       else header <> "\n" <> T.unlines waveBlocks
  where
    renderWave :: Int -> [RepoId] -> Text
    renderWave idx rids =
      let title = paint useColor CCyan ("Wave " <> T.pack (show idx))
                    <> paint useColor CDim (" (" <> T.pack (show (length rids)) <> ")")
          lines' = map renderItem rids
      in T.unlines (title : lines')

    renderItem :: RepoId -> Text
    renderItem rid =
      let kind = maybe KindOther riKind (Map.lookup rid (dgNodes graph))
          deps = sort (Set.toList (Map.findWithDefault Set.empty rid (dgDeps graph)))
          revs = sort (Set.toList (Map.findWithDefault Set.empty rid (dgDependents graph)))
          depTxt =
            if null deps
              then ""
              else paint useColor CDim ("  <- " <> T.intercalate ", " deps)
          revTxt =
            if null revs
              then ""
              else paint useColor CDim ("  -> " <> T.pack (show (length revs)) <> " downstream")
      in "  " <> padRight 24 rid
           <> paint useColor (kindColor kind) ("[" <> padRight 10 (repoKindLabel kind) <> "]")
           <> depTxt <> revTxt

renderGraphCycle :: Bool -> [RepoId] -> Text
renderGraphCycle useColor cyc =
  paint useColor CRed "ERROR: Dependency cycle detected: "
    <> T.intercalate " -> " cyc <> "\n"

renderGraphJson :: FilePath -> Maybe RepoId -> DepGraph -> TopoResult -> Text
renderGraphJson root mFocus graph topo =
  let activeList = case topo of
        TopoOk ws     -> concat ws
        TopoCycle cyc -> cyc
      nodeEntries =
        [ JObj
            [ ("id", JStr rid)
            , ("kind", JStr (maybe "git" (repoKindLabel . riKind) (Map.lookup rid (dgNodes graph))))
            , ("deps", JArr (map JStr (sort (Set.toList (Map.findWithDefault Set.empty rid (dgDeps graph))))))
            , ("dependents", JArr (map JStr (sort (Set.toList (Map.findWithDefault Set.empty rid (dgDependents graph))))))
            ]
        | rid <- sort activeList
        ]
  in encodeJsonPretty $ JObj $
       [ ("root", JStr (toDisplayPath root))
       , ("downstream_of", maybe JNull JStr mFocus)
       ]
       ++ case topo of
            TopoOk ws ->
              [ ("ok", JBool True)
              , ("waves", JArr [ JArr (map JStr w) | w <- ws ])
              , ("nodes", JArr nodeEntries)
              ]
            TopoCycle cyc ->
              [ ("ok", JBool False)
              , ("cycle", JArr (map JStr cyc))
              ]

-- ---------------------------------------------------------------------------
-- Test runner rendering
-- ---------------------------------------------------------------------------

renderStartLine :: Bool -> Int -> RepoId -> Text -> Text
renderStartLine useColor waveIdx rid cmdLabel =
  let waveTag = paint useColor CDim ("[W" <> T.pack (show waveIdx) <> "]")
  in waveTag <> " "
       <> paint useColor CCyan (padRight 8 "START") <> " "
       <> padRight 24 rid
       <> " - " <> cmdLabel

renderStreamLine :: Bool -> RepoId -> Text -> Text
renderStreamLine useColor rid line =
  paint useColor CDim ("[" <> rid <> "]") <> " " <> line

renderProgressLine :: Bool -> RepoRunResult -> Text
renderProgressLine useColor res =
  let waveTag = paint useColor CDim ("[W" <> T.pack (show (rrWave res)) <> "]")
      (stTxt, stCol) = statusBadge (rrStatus res)
      durTxt = case rrStatus res of
                 StatusSkipped _ -> ""
                 StatusDryRun    -> ""
                 _               -> " (" <> fmtDur (rrDurationSec res) <> ")"
      detail = case rrStatus res of
                 StatusSkipped reason -> " - " <> reason
                 StatusDryRun         -> " - " <> rrCommand res
                 _                    -> " - " <> rrCommand res
  in waveTag <> " "
       <> paint useColor stCol (padRight 8 stTxt) <> " "
       <> padRight 24 (rrRepoId res)
       <> paint useColor CDim durTxt
       <> detail

statusBadge :: RunStatus -> (Text, Color)
statusBadge StatusPass        = ("PASS", CGreen)
statusBadge (StatusFail code) = ("FAIL(" <> T.pack (show code) <> ")", CRed)
statusBadge StatusTimeout     = ("TIMEOUT", CRed)
statusBadge (StatusSkipped _) = ("SKIP", CYellow)
statusBadge StatusDryRun      = ("DRY-RUN", CCyan)

renderTestSummary :: Bool -> RunnerOpts -> Double -> [RepoRunResult] -> Text
renderTestSummary useColor opts elapsed results =
  let passN = length [ () | r <- results, rrStatus r == StatusPass ]
      failN = length [ () | r <- results, StatusFail _ <- [rrStatus r] ]
      toN   = length [ () | r <- results, rrStatus r == StatusTimeout ]
      skipN = length [ () | r <- results, StatusSkipped _ <- [rrStatus r] ]
      dryN  = length [ () | r <- results, rrStatus r == StatusDryRun ]
      failures = filter (isRunFailure . rrStatus) results
      summaryLine = T.concat
        [ paint useColor CBold "Result: "
        , paint useColor CGreen (T.pack (show passN) <> " passed")
        , ", "
        , paint useColor (if failN > 0 then CRed else CDim) (T.pack (show failN) <> " failed")
        , ", "
        , paint useColor (if toN > 0 then CRed else CDim) (T.pack (show toN) <> " timed out")
        , ", "
        , paint useColor CYellow (T.pack (show skipN) <> " skipped")
        , if dryN > 0 then ", " <> paint useColor CCyan (T.pack (show dryN) <> " dry-run") else ""
        , " | wall: ", fmtDur elapsed
        , " | jobs: ", T.pack (show (roJobs opts))
        , "\n"
        ]
      excerptBlocks = map (renderFailureExcerpt useColor) failures
  in "\n" <> summaryLine <> T.concat excerptBlocks

renderFailureExcerpt :: Bool -> RepoRunResult -> Text
renderFailureExcerpt useColor res =
  let title = paint useColor CRed ("\n--- Failure: " <> rrRepoId res <> " (" <> rrCommand res <> ") ---\n")
      logNote = case rrLogPath res of
                  Just p  -> paint useColor CDim ("Log saved: " <> toDisplayPath p <> "\n")
                  Nothing -> ""
      ls = splitLines (rrOutput res)
      maxLines = 25
      (truncNote, shown) =
        if length ls > maxLines
          then (paint useColor CDim ("... (" <> T.pack (show (length ls - maxLines)) <> " earlier lines omitted)\n"), drop (length ls - maxLines) ls)
          else ("", ls)
      body =
        if null shown
          then "(no output captured)\n"
          else T.unlines shown
  in title <> logNote <> truncNote <> body

renderTestJson :: FilePath -> RunnerOpts -> Double -> [[RepoId]] -> [RepoRunResult] -> Text
renderTestJson root opts elapsed waves results =
  let passN = length [ () | r <- results, rrStatus r == StatusPass ]
      failN = length [ () | r <- results, StatusFail _ <- [rrStatus r] ]
      toN   = length [ () | r <- results, rrStatus r == StatusTimeout ]
      skipN = length [ () | r <- results, StatusSkipped _ <- [rrStatus r] ]
      dryN  = length [ () | r <- results, rrStatus r == StatusDryRun ]
      repoTimeoutsObj = JObj
        [ (rid, JInt secs) | (rid, secs) <- Map.toAscList (roRepoTimeouts opts) ]
      repoCommandsObj = JObj
        [ (rid, JStr lbl) | (rid, (_, _, lbl)) <- Map.toAscList (roRepoCommands opts) ]
  in encodeJsonPretty $ JObj
       [ ("root", JStr (toDisplayPath root))
       , ("jobs", JInt (roJobs opts))
       , ("timeout_sec", JInt (roTimeoutSec opts))
       , ("repo_timeouts", repoTimeoutsObj)
       , ("repo_commands", repoCommandsObj)
       , ("dry_run", JBool (roDryRun opts))
       , ("fail_fast", JBool (roFailFast opts))
       , ("stream", JBool (roStream opts))
       , ("elapsed_sec", JNum elapsed)
       , ("waves", JArr [ JArr (map JStr w) | w <- waves ])
       , ("summary", JObj
           [ ("passed", JInt passN)
           , ("failed", JInt failN)
           , ("timed_out", JInt toN)
           , ("skipped", JInt skipN)
           , ("dry_run", JInt dryN)
           ])
       , ("results", JArr (map resultToJson results))
       ]

resultToJson :: RepoRunResult -> JVal
resultToJson r =
  let (stName, mCode, mReason) = case rrStatus r of
        StatusPass        -> ("pass" :: Text, Just (0 :: Int), Nothing)
        StatusFail c      -> ("fail", Just c, Nothing)
        StatusTimeout     -> ("timeout", Nothing, Just ("timed out" :: Text))
        StatusSkipped msg -> ("skipped", Nothing, Just msg)
        StatusDryRun      -> ("dry_run", Nothing, Nothing)
  in JObj
       [ ("repo", JStr (rrRepoId r))
       , ("wave", JInt (rrWave r))
       , ("status", JStr stName)
       , ("exit_code", maybe JNull JInt mCode)
       , ("reason", maybe JNull JStr mReason)
       , ("command", JStr (rrCommand r))
       , ("duration_sec", JNum (rrDurationSec r))
       , ("log_path", maybe JNull (JStr . toDisplayPath) (rrLogPath r))
       , ("output", JStr (rrOutput r))
       ]

-- ---------------------------------------------------------------------------
-- Doctor rendering
-- ---------------------------------------------------------------------------

renderDoctorReport :: Bool -> FilePath -> [ToolCheck] -> [DoctorIssue] -> Text
renderDoctorReport useColor _root tools issues =
  let toolHdr = paint useColor CBold ("Toolchain Checks (" <> hostPlatformLabel <> ")\n")
      nameColW = max 8 (maximum (0 : map (\tc -> T.length (tcName tc) + 2) tools))
      toolLines = map (renderTool nameColW) tools
      issueHdr = paint useColor CBold "\nWorkspace Hygiene\n"
      issueLines =
        if null issues
          then ["  " <> paint useColor CGreen "No issues detected."]
          else map renderIssue issues
      errN  = length [ () | i <- issues, diSeverity i == SevError ]
      warnN = length [ () | i <- issues, diSeverity i == SevWarn ]
      footer = "\nSummary: "
        <> paint useColor (if errN > 0 then CRed else CGreen) (T.pack (show errN) <> " errors")
        <> ", "
        <> paint useColor (if warnN > 0 then CYellow else CGreen) (T.pack (show warnN) <> " warnings")
        <> "\n"
  in toolHdr <> T.unlines toolLines <> issueHdr <> T.unlines issueLines <> footer
  where
    renderTool :: Int -> ToolCheck -> Text
    renderTool colW tc =
      case tcPath tc of
        Nothing ->
          "  " <> paint useColor CRed "MISSING" <> "  " <> padRight colW (tcName tc)
            <> "(not found on PATH)"
        Just p ->
          let ver = maybe "" (\v -> " - " <> v) (tcVersion tc)
          in "  " <> paint useColor CGreen "OK     " <> "  " <> padRight colW (tcName tc)
               <> paint useColor CDim (toDisplayPath p <> ver)

    renderIssue :: DoctorIssue -> Text
    renderIssue di =
      let (sevTxt, sevCol) = case diSeverity di of
            SevError -> ("ERROR", CRed)
            SevWarn  -> ("WARN ", CYellow)
          repoTag = maybe "" (\r -> "[" <> r <> "] ") (diRepoId di)
      in "  " <> paint useColor sevCol sevTxt <> "  "
           <> padRight 16 (diCode di) <> " "
           <> repoTag <> diMessage di

renderDoctorJson :: FilePath -> [ToolCheck] -> [DoctorIssue] -> Text
renderDoctorJson root tools issues =
  encodeJsonPretty $ JObj
    [ ("root", JStr (toDisplayPath root))
    , ("platform", JObj [("os", JStr hostOs), ("arch", JStr hostArch)])
    , ("tools", JArr (map toolToJson tools))
    , ("issues", JArr (map issueToJson issues))
    , ("error_count", JInt (length [ () | i <- issues, diSeverity i == SevError ]))
    , ("warning_count", JInt (length [ () | i <- issues, diSeverity i == SevWarn ]))
    ]
  where
    toolToJson tc = JObj
      [ ("name", JStr (tcName tc))
      , ("found", JBool (maybe False (const True) (tcPath tc)))
      , ("path", maybe JNull (JStr . toDisplayPath) (tcPath tc))
      , ("version", maybe JNull JStr (tcVersion tc))
      ]
    issueToJson di = JObj
      [ ("severity", JStr (if diSeverity di == SevError then "error" else "warn"))
      , ("repo", maybe JNull JStr (diRepoId di))
      , ("code", JStr (diCode di))
      , ("message", JStr (diMessage di))
      ]

fmtDur :: Double -> Text
fmtDur d = T.pack (showFFloat (Just 2) d "s")
