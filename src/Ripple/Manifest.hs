{-# LANGUAGE OverloadedStrings #-}

-- | Parsers for H @h.toml@ manifests, @Makefile@ targets, @CHANGELOG.md@
-- unreleased sections, and optional @.ripple.conf@ workspace configuration.
module Ripple.Manifest
  ( parseHManifest
  , parseChangelog
  , hasMakeTestTarget
  , parseWorkspaceConfig
  , stripTomlComment
  ) where

import Data.Char (isAlphaNum, isSpace)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Text.Read (readMaybe)

import Ripple.Platform (normalizeRepoId, splitLines)
import Ripple.Types

data ManifestSection
  = SecRoot
  | SecPackage
  | SecBuild
  | SecDeps
  | SecDevDeps
  | SecOther
  deriving (Eq, Show)

-- | Parse an @h.toml@ manifest supporting both @[package]@ table layout and
-- flat top-level keys, @[build]@ overrides, and @[dependencies]@ /
-- @[dev-dependencies]@ local path or inline table entries.
parseHManifest :: Text -> HManifest
parseHManifest input =
  let (_, mf) = foldl' step (SecRoot, emptyManifest) (splitLines input)
  in mf { mfDeps = reverse (mfDeps mf) }
  where
    step :: (ManifestSection, HManifest) -> Text -> (ManifestSection, HManifest)
    step (sec, mf) rawLine =
      let line = T.strip (stripTomlComment rawLine)
      in if T.null line
           then (sec, mf)
           else case parseSectionHeader line of
             Just nextSec -> (nextSec, mf)
             Nothing ->
               case parseKeyValue line of
                 Nothing -> (sec, mf)
                 Just (k, v) -> (sec, applyManifestKV sec k v mf)

parseSectionHeader :: Text -> Maybe ManifestSection
parseSectionHeader line
  | T.isPrefixOf "[" line && T.isSuffixOf "]" line && not (T.isPrefixOf "[[" line) =
      let inner = T.toLower (T.strip (T.drop 1 (T.dropEnd 1 line)))
      in Just $ case inner of
           "package"          -> SecPackage
           "build"            -> SecBuild
           "dependencies"     -> SecDeps
           "dev-dependencies" -> SecDevDeps
           _                  -> SecOther
  | otherwise = Nothing

applyManifestKV :: ManifestSection -> Text -> Text -> HManifest -> HManifest
applyManifestKV sec key val mf =
  case sec of
    SecRoot -> applyPkgField key val mf
    SecPackage -> applyPkgField key val mf
    SecBuild ->
      if key == "entry"
        then case mfEntry mf of
               Just _  -> mf
               Nothing -> mf { mfEntry = T.unpack <$> parseTomlString val }
        else mf
    SecDeps -> addDep False key val mf
    SecDevDeps -> addDep True key val mf
    SecOther -> mf

applyPkgField :: Text -> Text -> HManifest -> HManifest
applyPkgField key val mf =
  case key of
    "name"    -> mf { mfName = parseTomlString val }
    "version" -> mf { mfVersion = parseTomlString val }
    "license" -> mf { mfLicense = parseTomlString val }
    "entry"   -> mf { mfEntry = T.unpack <$> parseTomlString val }
    _         -> mf

addDep :: Bool -> Text -> Text -> HManifest -> HManifest
addDep isDev name val mf =
  let kind = parseDepSpec val
      dep  = ManifestDep { depName = name, depKind = kind, depIsDev = isDev }
  in mf { mfDeps = dep : mfDeps mf }

parseDepSpec :: Text -> DepKind
parseDepSpec raw =
  let v = T.strip raw
  in case parseTomlString v of
       Just s ->
         if isRemoteUrl s
           then DepOther s
           else DepLocalPath (T.unpack s)
       Nothing ->
         if T.isPrefixOf "{" v && T.isSuffixOf "}" v
           then parseInlineDepTable (T.drop 1 (T.dropEnd 1 v))
           else DepOther v

isRemoteUrl :: Text -> Bool
isRemoteUrl s =
  T.isPrefixOf "http://" s
    || T.isPrefixOf "https://" s
    || T.isPrefixOf "git+" s
    || T.isPrefixOf "ssh://" s

parseInlineDepTable :: Text -> DepKind
parseInlineDepTable inner =
  let pairs = [ kv | chunk <- splitTopLevelCommas inner
                   , Just kv <- [parseKeyValue (T.strip chunk)]
              ]
      lookupStr k = lookup k pairs >>= parseTomlString
  in case lookupStr "path" of
       Just p -> DepLocalPath (T.unpack p)
       Nothing ->
         case lookupStr "github" of
           Just repo ->
             let mTag = case lookupStr "tag" of
                          Just t  -> Just t
                          Nothing -> case lookupStr "rev" of
                                       Just r  -> Just r
                                       Nothing -> lookupStr "branch"
                 mSub = T.unpack <$> lookupStr "subdir"
             in DepGitHub repo mTag mSub
           Nothing -> DepOther ("{" <> inner <> "}")

splitTopLevelCommas :: Text -> [Text]
splitTopLevelCommas txt = go False False False [] [] (T.unpack txt)
  where
    go :: Bool -> Bool -> Bool -> String -> [Text] -> String -> [Text]
    go _ _ _ cur acc [] = reverse (T.pack (reverse cur) : acc)
    go inD inS esc cur acc (c:cs)
      | esc = go inD inS False (c : cur) acc cs
      | inD && c == '\\' = go True False True (c : cur) acc cs
      | inD && c == '"'  = go False False False (c : cur) acc cs
      | inS && c == '\'' = go False False False (c : cur) acc cs
      | not inD && not inS && c == '"'  = go True False False (c : cur) acc cs
      | not inD && not inS && c == '\'' = go False True False (c : cur) acc cs
      | not inD && not inS && c == ','  = go False False False [] (T.pack (reverse cur) : acc) cs
      | otherwise = go inD inS False (c : cur) acc cs

-- | Strip a trailing TOML @#@ comment while preserving @#@ inside quoted strings.
stripTomlComment :: Text -> Text
stripTomlComment txt = T.pack (go False False False (T.unpack txt))
  where
    go :: Bool -> Bool -> Bool -> String -> String
    go _ _ _ [] = []
    go inD inS esc (c:cs)
      | esc = c : go inD inS False cs
      | inD && c == '\\' = c : go True False True cs
      | inD && c == '"'  = c : go False False False cs
      | inS && c == '\'' = c : go False False False cs
      | not inD && not inS && c == '"'  = c : go True False False cs
      | not inD && not inS && c == '\'' = c : go False True False cs
      | not inD && not inS && c == '#'  = []
      | otherwise = c : go inD inS False cs

parseKeyValue :: Text -> Maybe (Text, Text)
parseKeyValue line =
  let (lhs, rhs) = T.breakOn "=" line
  in if T.null rhs
       then Nothing
       else
         let k = unquoteKey (T.strip lhs)
             v = T.strip (T.drop 1 rhs)
         in if T.null k then Nothing else Just (k, v)

unquoteKey :: Text -> Text
unquoteKey k = fromMaybe k (parseTomlString k)

parseTomlString :: Text -> Maybe Text
parseTomlString raw =
  let s = T.strip raw
  in if T.length s >= 2 && T.isPrefixOf "\"" s && T.isSuffixOf "\"" s
       then Just (unescapeBasic (T.drop 1 (T.dropEnd 1 s)))
       else if T.length s >= 2 && T.isPrefixOf "'" s && T.isSuffixOf "'" s
         then Just (T.drop 1 (T.dropEnd 1 s))
         else Nothing

unescapeBasic :: Text -> Text
unescapeBasic = T.pack . go . T.unpack
  where
    go :: String -> String
    go [] = []
    go ('\\':'"':cs)  = '"'  : go cs
    go ('\\':'\\':cs) = '\\' : go cs
    go ('\\':'n':cs)  = '\n' : go cs
    go ('\\':'t':cs)  = '\t' : go cs
    go ('\\':'r':cs)  = '\r' : go cs
    go (c:cs)         = c    : go cs

-- | Inspect @CHANGELOG.md@ contents for an @## [Unreleased]@ section and count
-- meaningful non-heading, non-comment body lines within it.
parseChangelog :: Text -> ChangelogState
parseChangelog content = goOutside (splitLines content)
  where
    goOutside :: [Text] -> ChangelogState
    goOutside [] = ChangelogNoUnreleased
    goOutside (l:ls)
      | isUnreleasedHeading l = goInside 0 False ls
      | otherwise             = goOutside ls

    goInside :: Int -> Bool -> [Text] -> ChangelogState
    goInside n _ [] =
      if n > 0 then ChangelogUnreleasedOk n else ChangelogUnreleasedEmpty
    goInside n inComment (l:ls)
      | isLevel2Heading l =
          if n > 0 then ChangelogUnreleasedOk n else ChangelogUnreleasedEmpty
      | inComment =
          if T.isInfixOf "-->" l
            then goInside n False ls
            else goInside n True ls
      | otherwise =
          let s = T.strip l
          in if T.null s || T.isPrefixOf "#" s || isHorizontalRule s
               then goInside n False ls
               else if T.isPrefixOf "<!--" s
                 then goInside n (not (T.isInfixOf "-->" s)) ls
                 else goInside (n + 1) False ls

isLevel2Heading :: Text -> Bool
isLevel2Heading l =
  let s = T.stripStart l
  in T.isPrefixOf "## " s || s == "##"

isUnreleasedHeading :: Text -> Bool
isUnreleasedHeading l =
  isLevel2Heading l &&
    let rest = T.toLower (T.strip (T.drop 2 (T.stripStart l)))
    in T.isPrefixOf "[unreleased]" rest || rest == "unreleased" || T.isPrefixOf "unreleased " rest

isHorizontalRule :: Text -> Bool
isHorizontalRule s =
  T.length s >= 3 && (T.all (== '-') s || T.all (== '*') s || T.all (== '_') s)

-- | Return 'True' if a @Makefile@ declares an explicit @test:@ target rule.
-- Ignores comments, recipe lines, variable assignments (@test := ...@),
-- @.PHONY:@ declarations, and prefixed target names such as @test-unit:@.
hasMakeTestTarget :: Text -> Bool
hasMakeTestTarget content = any isTestRule (splitLines content)
  where
    isTestRule :: Text -> Bool
    isTestRule line =
      case T.uncons line of
        Nothing -> False
        Just (c, _)
          | c == '#' || isSpace c -> False
          | otherwise ->
              let (lhs, rest) = T.breakOn ":" line
              in if T.null rest
                   then False
                   else
                     let afterColon = T.drop 1 rest
                         isAssignOp = T.isPrefixOf "=" afterColon
                                   || T.isPrefixOf ":=" afterColon
                                   || T.any (== '=') lhs
                     in not isAssignOp && "test" `elem` targetWords lhs

    targetWords :: Text -> [Text]
    targetWords lhs =
      filter (not . T.null) (T.words (T.strip lhs))

-- | Parse optional @.ripple.conf@ workspace configuration supporting flat
-- @key = value@ settings (@jobs@, @timeout@, @include_compiler@, @skip@)
-- and an optional @[skip]@ section listing repository IDs.
parseWorkspaceConfig :: Text -> WorkspaceConfig
parseWorkspaceConfig input =
  let (_, cfg) = foldl' step (False, defaultWorkspaceConfig) (splitLines input)
  in cfg { wcSkip = reverse (wcSkip cfg) }
  where
    step :: (Bool, WorkspaceConfig) -> Text -> (Bool, WorkspaceConfig)
    step (inSkipSec, cfg) rawLine =
      let line = T.strip (stripTomlComment rawLine)
      in if T.null line
           then (inSkipSec, cfg)
           else if T.isPrefixOf "[" line && T.isSuffixOf "]" line
             then
               let hdr = T.toLower (T.strip (T.drop 1 (T.dropEnd 1 line)))
               in (hdr == "skip", cfg)
             else if inSkipSec
               then
                 case parseKeyValue line of
                   Just (k, v) ->
                     if parseBoolDefault True v
                       then (True, cfg { wcSkip = normalizeRepoId k : wcSkip cfg })
                       else (True, cfg)
                   Nothing ->
                     let repo = normalizeRepoId (fromMaybe line (parseTomlString line))
                     in if isValidRepoToken repo
                          then (True, cfg { wcSkip = repo : wcSkip cfg })
                          else (True, cfg)
               else
                 case parseKeyValue line of
                   Nothing -> (False, cfg)
                   Just (k, v) -> (False, applyConfKV (T.toLower k) v cfg)

    applyConfKV :: Text -> Text -> WorkspaceConfig -> WorkspaceConfig
    applyConfKV k v cfg =
      case k of
        "jobs" ->
          case readMaybe (T.unpack v) of
            Just n | n > 0 -> cfg { wcJobs = Just n }
            _              -> cfg
        "timeout" ->
          case readMaybe (T.unpack v) of
            Just n | n > 0 -> cfg { wcTimeout = Just n }
            _              -> cfg
        "include_compiler" ->
          cfg { wcIncludeCompiler = parseBool v }
        "include-compiler" ->
          cfg { wcIncludeCompiler = parseBool v }
        "skip" ->
          let items = [ s | rawItem <- T.splitOn "," (fromMaybe v (parseTomlString v))
                          , let s = normalizeRepoId rawItem
                          , not (T.null s)
                      ]
          in cfg { wcSkip = reverse items ++ wcSkip cfg }
        _ -> cfg

parseBool :: Text -> Maybe Bool
parseBool v =
  case T.toLower (T.strip v) of
    "true"  -> Just True
    "1"     -> Just True
    "yes"   -> Just True
    "false" -> Just False
    "0"     -> Just False
    "no"    -> Just False
    _       -> Nothing

parseBoolDefault :: Bool -> Text -> Bool
parseBoolDefault def v = fromMaybe def (parseBool v)

isValidRepoToken :: Text -> Bool
isValidRepoToken t =
  not (T.null t) && T.all (\c -> isAlphaNum c || c `elem` ("-_./" :: String)) t
