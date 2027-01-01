{-# LANGUAGE OverloadedStrings #-}

-- | Directed dependency graph construction, Kahn's topological wave scheduler,
-- cycle path extraction, transitive downstream reachability, and Graphviz DOT
-- rendering.
module Ripple.Graph
  ( buildDepGraph
  , buildDepGraphWith
  , resolveSelectorMap
  , resolveConfigDeps
  , resolveConfigCommands
  , selectDoctorTools
  , topoWaves
  , findCycle
  , downstreamOf
  , upstreamOf
  , resolveRepoSelector
  , resolveLexicalPath
  , renderDot
  , findBrokenLocalDeps
  , auditWorkspace
  , auditWorkspaceWith
  ) where

import Data.Char (isAsciiLower, isAsciiUpper, toUpper)
import Data.List (intercalate, sort)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import System.Directory (doesDirectoryExist, doesFileExist)

import Ripple.Manifest (splitCommandLine)
import Ripple.Platform (normalizePathText, normalizeRepoId, toDisplayPath, toNativePath)
import Ripple.Types

data PathRoot
  = RootRelative
  | RootPosix
  | RootDrive Char
  | RootUnc String String
  deriving (Eq, Show)

-- | Lexically resolve a path against a base directory by normalizing @\\@ and
-- @/@ separators and collapsing @.@ and @..@ components without requiring the
-- target path to exist on disk. Handles POSIX absolute paths, Windows drive
-- paths (e.g. @C:\\ws\\app@), UNC paths (e.g. @\\\\server\\share\\ws@), and
-- relative paths identically across all host operating systems.
resolveLexicalPath :: FilePath -> FilePath -> FilePath
resolveLexicalPath base rel =
  let (baseRoot, baseSegs) = splitPathRoot base
      (relRoot, relSegs)   = splitPathRoot rel
      (root, rawSegs) =
        case relRoot of
          RootRelative -> (baseRoot, baseSegs ++ relSegs)
          RootPosix ->
            case baseRoot of
              RootDrive d -> (RootDrive d, relSegs)
              _           -> (RootPosix, relSegs)
          RootDrive d   -> (RootDrive d, relSegs)
          RootUnc s h   -> (RootUnc s h, relSegs)
      isAbs     = root /= RootRelative
      collapsed = reverse (foldl' (step isAbs) [] rawSegs)
  in renderNormalizedPath root collapsed
  where
    step :: Bool -> [String] -> String -> [String]
    step _     acc "."  = acc
    step _     acc ""   = acc
    step isAbs acc ".." =
      case acc of
        []       -> if isAbs then [] else [".."]
        ("..":_) -> ".." : acc
        (_:xs)   -> xs
    step _     acc seg  = seg : acc

splitPathRoot :: FilePath -> (PathRoot, [String])
splitPathRoot raw =
  let cleaned = stripWinExtendedPrefix raw
  in case cleaned of
       ('\\' : '\\' : rest) -> parseUnc rest
       _ ->
         let norm = map (\c -> if c == '\\' then '/' else c) cleaned
         in case norm of
              (d : ':' : '/' : rest) | isAsciiAlpha d ->
                (RootDrive (toUpper d), splitSlashSegs rest)
              [d, ':'] | isAsciiAlpha d ->
                (RootDrive (toUpper d), [])
              (d : ':' : rest) | isAsciiAlpha d ->
                (RootDrive (toUpper d), splitSlashSegs rest)
              ('/' : rest) ->
                (RootPosix, splitSlashSegs rest)
              _ ->
                (RootRelative, splitSlashSegs norm)
  where
    isAsciiAlpha :: Char -> Bool
    isAsciiAlpha c = isAsciiLower c || isAsciiUpper c

    stripWinExtendedPrefix :: FilePath -> FilePath
    stripWinExtendedPrefix ('\\' : '\\' : '?' : '\\' : 'U' : 'N' : 'C' : '\\' : rest) =
      '\\' : '\\' : rest
    stripWinExtendedPrefix ('\\' : '\\' : '?' : '\\' : rest) = rest
    stripWinExtendedPrefix ('/' : '/' : '?' : '/' : rest)    = rest
    stripWinExtendedPrefix p                                 = p

    parseUnc :: FilePath -> (PathRoot, [String])
    parseUnc rest =
      let norm = map (\c -> if c == '\\' then '/' else c) rest
      in case splitSlashSegs norm of
           (srv : shr : segs) -> (RootUnc srv shr, segs)
           segs               -> (RootPosix, segs)

splitSlashSegs :: FilePath -> [String]
splitSlashSegs = filter (not . null) . go
  where
    go :: String -> [String]
    go [] = []
    go s  =
      let (chunk, rest) = break (== '/') s
      in case rest of
           []     -> [chunk]
           (_:xs) -> chunk : go xs

renderNormalizedPath :: PathRoot -> [String] -> FilePath
renderNormalizedPath RootRelative []    = "."
renderNormalizedPath RootRelative segs  = intercalate "/" segs
renderNormalizedPath RootPosix []       = "/"
renderNormalizedPath RootPosix segs     = "/" ++ intercalate "/" segs
renderNormalizedPath (RootDrive d) []   = [d, ':', '/']
renderNormalizedPath (RootDrive d) segs = [d, ':', '/'] ++ intercalate "/" segs
renderNormalizedPath (RootUnc s h) []   = "//" ++ s ++ "/" ++ h ++ "/"
renderNormalizedPath (RootUnc s h) segs = "//" ++ s ++ "/" ++ h ++ "/" ++ intercalate "/" segs

-- | Construct the workspace dependency graph across all discovered repositories
-- and nested packages.
--
-- When @includeCompiler@ is 'True', top-level H packages and monorepos depend
-- on the discovered H compiler repository (containing @compiler/@ and
-- @bootstrap/@). Nested monorepo packages depend on their parent monorepo,
-- and manifest local path or matching workspace GitHub dependencies add
-- directed dependency edges.
buildDepGraph :: Bool -> [RepoInfo] -> DepGraph
buildDepGraph includeCompiler = buildDepGraphWith includeCompiler Map.empty

-- | Like 'buildDepGraph', additionally wiring manual dependency edges from
-- @.ripple.conf@ (@[deps]@ / @deps.<repo>@) as 'EdgeManualConfig', skipping
-- self-edges and unknown targets.
buildDepGraphWith :: Bool -> Map RepoId [RepoId] -> [RepoInfo] -> DepGraph
buildDepGraphWith includeCompiler manualDeps repos =
  let nodeMap = Map.fromList [ (riId r, r) | r <- repos ]
      pathMap = Map.fromList [ (resolveLexicalPath "/" (riPath r), riId r) | r <- repos ]
      compIds = [ riId r | r <- repos, riKind r == KindHCompiler ]
      initDeps = Map.fromList [ (riId r, Set.empty) | r <- repos ]
      rawEdges = concatMap (edgesForRepo includeCompiler compIds manualDeps nodeMap pathMap) repos
      (depsMap, revMap, reasonMap) =
        foldl' addEdge (initDeps, initDeps, Map.empty) rawEdges
  in DepGraph
       { dgNodes      = nodeMap
       , dgDeps       = depsMap
       , dgDependents = revMap
       , dgEdgeReason = reasonMap
       }
  where
    addEdge
      :: (Map RepoId (Set RepoId), Map RepoId (Set RepoId), Map (RepoId, RepoId) EdgeReason)
      -> (RepoId, RepoId, EdgeReason)
      -> (Map RepoId (Set RepoId), Map RepoId (Set RepoId), Map (RepoId, RepoId) EdgeReason)
    addEdge (dm, rm, em) (src, dep, reason) =
      ( Map.insertWith Set.union src (Set.singleton dep) dm
      , Map.insertWith Set.union dep (Set.singleton src) rm
      , Map.insertWith (\_ old -> old) (src, dep) reason em
      )

-- | Resolve a selector-keyed configuration map against discovered repositories,
-- giving exact 'RepoId' matches precedence over manifest-name or basename
-- matches.
resolveSelectorMap :: [RepoInfo] -> Map RepoId a -> Map RepoId a
resolveSelectorMap repos rawMap =
  let resolved =
        [ (rid, tok == rid, val)
        | (tok, val) <- Map.toList rawMap
        , Right rid <- [resolveRepoSelector repos tok]
        ]
  in Map.fromList $
       [ (rid, val) | (rid, False, val) <- resolved ]
       ++ [ (rid, val) | (rid, True, val) <- resolved ]

-- | Resolve configured manual dependencies from @.ripple.conf@ against
-- discovered repositories.
resolveConfigDeps :: WorkspaceConfig -> [RepoInfo] -> Map RepoId [RepoId]
resolveConfigDeps cfg repos =
  Map.map resolveList (resolveSelectorMap repos (wcRepoDeps cfg))
  where
    resolveList :: [RepoId] -> [RepoId]
    resolveList toks =
      [ depId | tok <- toks, Right depId <- [resolveRepoSelector repos tok] ]

-- | Resolve configured custom test commands from @.ripple.conf@ against
-- discovered repositories.
resolveConfigCommands :: WorkspaceConfig -> [RepoInfo] -> Map RepoId Text
resolveConfigCommands cfg repos =
  resolveSelectorMap repos (wcRepoCommands cfg)

-- | Choose toolchain executables to check in @ripple doctor@. When
-- 'wcTools' is non-empty, returns those tools exactly (deduped in order).
-- Otherwise selects tools matching the discovered workspace ecosystems plus
-- executables referenced by resolved custom commands.
selectDoctorTools :: WorkspaceConfig -> [RepoInfo] -> FilePath -> [Text]
selectDoctorTools cfg repos makeExe
  | not (null (wcTools cfg)) = nubStable (wcTools cfg)
  | otherwise =
      let hasMake   = null repos || any (\r -> riHasMakefile r || riTestPlan r == RunMakeTest) repos
          hasH      = any (isHKind . riKind) repos
          hasRust   = any (\r -> riKind r == KindRust) repos
          hasGo     = any (\r -> riKind r == KindGo) repos
          hasNode   = any (\r -> riKind r == KindNode) repos
          hasPytest = any (\r -> riKind r == KindPython && isPytestPlan (riTestPlan r)) repos
          hasHs     = any (\r -> riKind r == KindHaskell) repos
          hasZig    = any (\r -> riKind r == KindZig) repos
          cmdExecs  =
            [ T.pack exe
            | rawCmd <- Map.elems (resolveConfigCommands cfg repos)
            , Just (exe, _) <- [splitCommandLine rawCmd]
            ]
      in nubStable $
           ["git"]
           ++ [ T.pack makeExe | hasMake ]
           ++ (if hasH then ["hlc", "hlpkg", "hvc"] else [])
           ++ [ "cargo" | hasRust ]
           ++ [ "go" | hasGo ]
           ++ [ "npm" | hasNode ]
           ++ [ "pytest" | hasPytest ]
           ++ [ "cabal" | hasHs ]
           ++ [ "zig" | hasZig ]
           ++ cmdExecs
  where
    isPytestPlan :: TestPlan -> Bool
    isPytestPlan (RunCommand "pytest" _) = True
    isPytestPlan _                       = False

    nubStable :: [Text] -> [Text]
    nubStable = go Set.empty
      where
        go _ [] = []
        go seen (x:xs)
          | Set.member x seen = go seen xs
          | otherwise         = x : go (Set.insert x seen) xs

edgesForRepo
  :: Bool
  -> [RepoId]
  -> Map RepoId [RepoId]
  -> Map RepoId RepoInfo
  -> Map FilePath RepoId
  -> RepoInfo
  -> [(RepoId, RepoId, EdgeReason)]
edgesForRepo includeCompiler compIds manualDeps nodeMap pathMap repo =
  compilerEdges ++ monorepoEdges ++ manifestEdges ++ manualEdges
  where
    rid = riId repo

    compilerEdges :: [(RepoId, RepoId, EdgeReason)]
    compilerEdges
      | not includeCompiler = []
      | riIsNested repo     = []
      | riKind repo `elem` [KindHPackage, KindHMonorepo] =
          [ (rid, cid, EdgeCompilerToolchain) | cid <- compIds, cid /= rid ]
      | otherwise = []

    monorepoEdges :: [(RepoId, RepoId, EdgeReason)]
    monorepoEdges =
      case riParentRepo repo of
        Just pid
          | Just pInfo <- Map.lookup pid nodeMap
          , riKind pInfo == KindHMonorepo
          , pid /= rid ->
              [(rid, pid, EdgeMonorepoMember)]
        _ -> []

    manifestEdges :: [(RepoId, RepoId, EdgeReason)]
    manifestEdges =
      case riManifest repo of
        Nothing -> []
        Just mf -> concatMap (resolveManifestDep rid (riPath repo) nodeMap pathMap) (mfDeps mf)

    manualEdges :: [(RepoId, RepoId, EdgeReason)]
    manualEdges =
      [ (rid, depId, EdgeManualConfig)
      | depId <- Map.findWithDefault [] rid manualDeps
      , Map.member depId nodeMap
      , depId /= rid
      ]

resolveManifestDep
  :: RepoId
  -> FilePath
  -> Map RepoId RepoInfo
  -> Map FilePath RepoId
  -> ManifestDep
  -> [(RepoId, RepoId, EdgeReason)]
resolveManifestDep srcId srcPath nodeMap pathMap dep =
  case depKind dep of
    DepLocalPath rel ->
      let targetPath = resolveLexicalPath srcPath rel
      in case Map.lookup targetPath pathMap of
           Just targetId -> [(srcId, targetId, EdgeManifestPath)]
           Nothing       -> []
    DepGitHub slug _ mSubdir ->
      let normSlug = normalizePathText slug
          repoBase = case T.splitOn "/" normSlug of
                       [] -> normSlug
                       xs -> lastElem normSlug xs
          candidateIds =
            case mSubdir of
              Just sub ->
                let normSub = T.dropWhile (== '/') (T.dropWhileEnd (== '/') (normalizePathText (T.pack sub)))
                in if T.null normSub then [repoBase] else [repoBase <> "/" <> normSub, repoBase]
              Nothing  -> [repoBase]
      in case filter (`Map.member` nodeMap) candidateIds of
           (targetId : _) | targetId /= srcId -> [(srcId, targetId, EdgeManifestGitHub)]
           _ -> []
    DepOther _ -> []

lastElem :: Text -> [Text] -> Text
lastElem def []     = def
lastElem _   [x]    = x
lastElem def (_:xs) = lastElem def xs

-- | Compute topological execution waves over a subset of graph nodes using
-- Kahn's algorithm. Nodes in wave 0 have no in-subset dependencies; every
-- subsequent wave depends only on nodes in earlier waves. Returns 'TopoCycle'
-- with a closed cycle path if any cycle exists within the subset.
topoWaves :: DepGraph -> Set RepoId -> TopoResult
topoWaves graph activeSet =
  let nodes = Set.intersection activeSet (Map.keysSet (dgNodes graph))
      subDeps = Map.fromList
        [ (n, Set.intersection nodes (Map.findWithDefault Set.empty n (dgDeps graph)))
        | n <- Set.toList nodes
        ]
      subRevs = Map.fromList
        [ (n, Set.intersection nodes (Map.findWithDefault Set.empty n (dgDependents graph)))
        | n <- Set.toList nodes
        ]
      inDeg0 = Map.map Set.size subDeps
  in go subDeps subRevs inDeg0 []
  where
    go
      :: Map RepoId (Set RepoId)
      -> Map RepoId (Set RepoId)
      -> Map RepoId Int
      -> [[RepoId]]
      -> TopoResult
    go subDeps subRevs inDeg acc
      | Map.null inDeg = TopoOk (reverse acc)
      | otherwise =
          let ready = sort [ n | (n, d) <- Map.toList inDeg, d == 0 ]
          in if null ready
               then
                 let remNodes = Map.keysSet inDeg
                     remDeps  = Map.map (Set.intersection remNodes)
                                  (Map.restrictKeys subDeps remNodes)
                 in TopoCycle (findCycle remDeps)
               else
                 let inDeg1   = foldl' (flip Map.delete) inDeg ready
                     affected = concatMap
                       (\r -> Set.toList (Map.findWithDefault Set.empty r subRevs))
                       ready
                     inDeg2   = foldl' (\m k -> Map.adjust (subtract 1) k m) inDeg1 affected
                 in go subDeps subRevs inDeg2 (ready : acc)

-- | Extract a deterministic closed dependency cycle @[u, ..., u]@ from a
-- subgraph containing at least one directed cycle.
findCycle :: Map RepoId (Set RepoId) -> [RepoId]
findCycle depsMap = goStarts (sort (Map.keys depsMap)) Set.empty
  where
    goStarts :: [RepoId] -> Set RepoId -> [RepoId]
    goStarts [] _ = []
    goStarts (u:us) visited
      | Set.member u visited = goStarts us visited
      | otherwise =
          case dfs u [] Set.empty visited of
            Left cyc       -> cyc
            Right visited' -> goStarts us visited'

    dfs
      :: RepoId
      -> [RepoId]
      -> Set RepoId
      -> Set RepoId
      -> Either [RepoId] (Set RepoId)
    dfs u stack inStack visited =
      let stack'   = u : stack
          inStack' = Set.insert u inStack
          nbrs     = sort (Set.toList (Map.findWithDefault Set.empty u depsMap))
      in explore nbrs stack' inStack' visited
      where
        explore [] _ _ vis = Right (Set.insert u vis)
        explore (v:vs) stk inStk vis
          | not (Map.member v depsMap) = explore vs stk inStk vis
          | Set.member v inStk =
              let prefix = takeWhile (/= v) stk
                  cyc    = v : reverse prefix ++ [v]
              in Left cyc
          | Set.member v vis = explore vs stk inStk vis
          | otherwise =
              case dfs v stk inStk vis of
                Left cyc   -> Left cyc
                Right vis' -> explore vs stk inStk vis'

-- | Compute all transitive downstream dependents of a repository (excluding
-- the repository itself).
downstreamOf :: DepGraph -> RepoId -> Set RepoId
downstreamOf graph start = bfs (Set.toList initial) Set.empty
  where
    initial = Map.findWithDefault Set.empty start (dgDependents graph)
    bfs [] seen = seen
    bfs (x:xs) seen
      | x == start || Set.member x seen = bfs xs seen
      | otherwise =
          let next = Set.toList (Map.findWithDefault Set.empty x (dgDependents graph))
          in bfs (xs ++ next) (Set.insert x seen)

-- | Compute all transitive upstream dependencies of a repository (excluding
-- the repository itself).
upstreamOf :: DepGraph -> RepoId -> Set RepoId
upstreamOf graph start = bfs (Set.toList initial) Set.empty
  where
    initial = Map.findWithDefault Set.empty start (dgDeps graph)
    bfs [] seen = seen
    bfs (x:xs) seen
      | x == start || Set.member x seen = bfs xs seen
      | otherwise =
          let next = Set.toList (Map.findWithDefault Set.empty x (dgDeps graph))
          in bfs (xs ++ next) (Set.insert x seen)

-- | Resolve a user-supplied repository selector by exact 'RepoId' first,
-- falling back to an unambiguous manifest name or directory basename.
resolveRepoSelector :: [RepoInfo] -> Text -> Either Text RepoId
resolveRepoSelector repos rawSel =
  let sel = normalizeRepoId rawSel
      exact = [ riId r | r <- repos, riId r == sel ]
  in case exact of
       [rid] -> Right rid
       _ ->
         let byName = sort
               [ riId r
               | r <- repos
               , riName r == sel || basenameOf (riId r) == sel
               ]
         in case byName of
              []    -> Left ("Unknown repository: " <> sel)
              [rid] -> Right rid
              many  -> Left ("Ambiguous repository '" <> sel <> "'; matches: " <> T.intercalate ", " many)
  where
    basenameOf :: RepoId -> Text
    basenameOf rid =
      case T.splitOn "/" rid of
        [] -> rid
        xs -> lastElem rid xs

-- | Render a Graphviz DOT graph for the selected node subset. Edges are drawn
-- from upstream dependency to downstream dependent so @rankdir=LR@ flows left
-- to right in execution order.
renderDot :: DepGraph -> Set RepoId -> Maybe RepoId -> Text
renderDot graph activeSet mFocus =
  let nodes = sort (Set.toList (Set.intersection activeSet (Map.keysSet (dgNodes graph))))
      nodeLines = map renderNode nodes
      edgeLines =
        [ "  " <> dotQuote dep <> " -> " <> dotQuote src <> edgeStyle (Map.lookup (src, dep) (dgEdgeReason graph)) <> ";"
        | src <- nodes
        , dep <- sort (Set.toList (Set.intersection activeSet (Map.findWithDefault Set.empty src (dgDeps graph))))
        ]
  in T.unlines $
       [ "digraph ripple {"
       , "  rankdir=LR;"
       , "  node [shape=box, style=rounded, fontname=\"monospace\"];"
       ]
       ++ nodeLines
       ++ edgeLines
       ++ ["}"]
  where
    renderNode :: RepoId -> Text
    renderNode rid =
      let mInfo = Map.lookup rid (dgNodes graph)
          kind  = maybe KindOther riKind mInfo
          labelVal = "\"" <> dotEscape rid <> "\\n[" <> dotEscape (repoKindLabel kind) <> "]\""
          attrs =
            [ "label=" <> labelVal ]
            ++ (if Just rid == mFocus then ["penwidth=2.5", "color=\"#c0392b\""] else kindStyle kind)
      in "  " <> dotQuote rid <> " [" <> T.intercalate ", " attrs <> "];"

    kindStyle :: RepoKind -> [Text]
    kindStyle KindHCompiler = ["color=\"#8e44ad\"", "penwidth=2"]
    kindStyle KindHMonorepo = ["color=\"#2980b9\"", "penwidth=1.5"]
    kindStyle KindHPackage  = ["color=\"#27ae60\""]
    kindStyle KindRust      = ["color=\"#ce422b\""]
    kindStyle KindGo        = ["color=\"#00add8\""]
    kindStyle KindNode      = ["color=\"#68a063\""]
    kindStyle KindPython    = ["color=\"#3776ab\""]
    kindStyle KindHaskell   = ["color=\"#5e5086\""]
    kindStyle KindZig       = ["color=\"#d35400\""]
    kindStyle KindMake      = ["color=\"#7f8c8d\""]
    kindStyle KindOther     = ["color=\"#95a5a6\""]

    edgeStyle :: Maybe EdgeReason -> Text
    edgeStyle (Just EdgeCompilerToolchain) = " [style=dashed, color=\"#8e44ad\"]"
    edgeStyle (Just EdgeManifestGitHub)    = " [style=dotted, color=\"#2980b9\"]"
    edgeStyle (Just EdgeMonorepoMember)    = " [color=\"#7f8c8d\"]"
    edgeStyle (Just EdgeManualConfig)      = " [style=bold, color=\"#e67e22\"]"
    edgeStyle _                            = ""

    dotEscape :: Text -> Text
    dotEscape t = T.replace "\"" "\\\"" (T.replace "\\" "\\\\" t)

    dotQuote :: Text -> Text
    dotQuote t = "\"" <> dotEscape t <> "\""

-- | Find local path dependencies declared in @h.toml@ whose resolved target
-- directory does not exist on disk.
findBrokenLocalDeps :: [RepoInfo] -> IO [(RepoId, Text, FilePath, FilePath)]
findBrokenLocalDeps repos = fmap concat $ mapM checkRepo repos
  where
    checkRepo :: RepoInfo -> IO [(RepoId, Text, FilePath, FilePath)]
    checkRepo repo =
      case riManifest repo of
        Nothing -> pure []
        Just mf -> fmap concat $ mapM (checkDep repo) (mfDeps mf)

    checkDep :: RepoInfo -> ManifestDep -> IO [(RepoId, Text, FilePath, FilePath)]
    checkDep repo dep =
      case depKind dep of
        DepLocalPath rel -> do
          let resolved = resolveLexicalPath (riPath repo) rel
          exists <- doesDirectoryExist (toNativePath resolved)
          if exists
            then pure []
            else pure [(riId repo, depName dep, rel, resolved)]
        _ -> pure []

-- | Audit workspace hygiene across all discovered repositories and nested
-- packages using default workspace configuration.
auditWorkspace :: [RepoInfo] -> IO [DoctorIssue]
auditWorkspace = auditWorkspaceWith defaultWorkspaceConfig

-- | Audit workspace hygiene across all discovered repositories and nested
-- packages: broken local manifest path dependencies, dependency graph cycles
-- (including manual @.ripple.conf@ @[deps]@), detached HEADs, changelog drift
-- on non-main branches (unless @wcCheckChangelog == Just False@), and missing
-- manifest entry files.
auditWorkspaceWith :: WorkspaceConfig -> [RepoInfo] -> IO [DoctorIssue]
auditWorkspaceWith cfg repos = do
  broken <- findBrokenLocalDeps repos
  let manifestMap = Map.fromList
        [ (riId r, maybe "manifest" toDisplayPath (riManifestFile r)) | r <- repos ]
      manifestLabel rid = Map.findWithDefault "manifest" rid manifestMap
      brokenIssues =
        [ DoctorIssue
            { diSeverity = SevError
            , diRepoId   = Just rid
            , diCode     = "BROKEN_DEP"
            , diMessage  = manifestLabel rid <> " dependency '" <> depNm <> "' points to missing path '" <> toDisplayPath rel <> "'"
            }
        | (rid, depNm, rel, _) <- broken
        ]
  let graph = buildDepGraphWith False (resolveConfigDeps cfg repos) repos
      cycleIssues =
        case topoWaves graph (Map.keysSet (dgNodes graph)) of
          TopoOk _      -> []
          TopoCycle cyc ->
            [ DoctorIssue
                { diSeverity = SevError
                , diRepoId   = Nothing
                , diCode     = "DEP_CYCLE"
                , diMessage  = "Dependency cycle: " <> T.intercalate " -> " cyc
                }
            ]
  let detachedIssues =
        [ DoctorIssue
            { diSeverity = SevWarn
            , diRepoId   = Just (riId r)
            , diCode     = "DETACHED_HEAD"
            , diMessage  = "Repository HEAD is detached"
            }
        | r <- repos
        , not (riIsNested r)
        , giIsGitRepo (riGit r)
        , giDetached (riGit r)
        ]
  let driftIssues =
        if wcCheckChangelog cfg == Just False
          then []
          else
            [ DoctorIssue
                { diSeverity = SevWarn
                , diRepoId   = Just (riId r)
                , diCode     = "CHANGELOG_DRIFT"
                , diMessage  = "Branch '" <> giBranch (riGit r)
                    <> "' has local changes or commits past tag without populated ## [Unreleased] entries"
                }
            | r <- repos
            , riChangelogDrift r
            ]
  missingEntries <- fmap concat $ mapM checkEntry repos
  pure (brokenIssues ++ cycleIssues ++ detachedIssues ++ driftIssues ++ missingEntries)
  where
    checkEntry :: RepoInfo -> IO [DoctorIssue]
    checkEntry r =
      case riManifest r >>= mfEntry of
        Nothing -> pure []
        Just ent -> do
          let p = resolveLexicalPath (riPath r) ent
              mfLbl = maybe "manifest" toDisplayPath (riManifestFile r)
          exists <- doesFileExist (toNativePath p)
          if exists
            then pure []
            else pure
              [ DoctorIssue
                  { diSeverity = SevWarn
                  , diRepoId   = Just (riId r)
                  , diCode     = "MISSING_ENTRY"
                  , diMessage  = mfLbl <> " entry '" <> toDisplayPath ent <> "' does not exist"
                  }
              ]
