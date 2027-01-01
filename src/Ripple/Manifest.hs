{-# LANGUAGE OverloadedStrings #-}

-- | Parsers for multi-ecosystem project manifests (@h.toml@, @Cargo.toml@,
-- @go.mod@, @package.json@, @pyproject.toml@, @*.cabal@, @build.zig.zon@),
-- @Makefile@ targets, @CHANGELOG.md@ unreleased sections, quote-aware command
-- lines, and optional @.ripple.conf@ workspace configuration.
module Ripple.Manifest
  ( parseHManifest
  , parseCargoToml
  , parseGoMod
  , parsePackageJson
  , hasPackageJsonTestScript
  , parsePyprojectToml
  , parseCabalFile
  , hasCabalTestSuite
  , parseBuildZigZon
  , splitCommandLine
  , parseChangelog
  , hasMakeTestTarget
  , parseWorkspaceConfig
  , stripTomlComment
  ) where

import Control.Applicative ((<|>))
import Data.Char (chr, digitToInt, isAlphaNum, isAsciiLower, isAsciiUpper, isHexDigit, isSpace, ord)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Text.Read (readMaybe)

import Ripple.Platform (normalizeRepoId, splitLines, stripBom)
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

unwrapSingleTomlString :: Text -> Text
unwrapSingleTomlString raw =
  let s = T.strip raw
  in case T.unpack s of
       ('"' : rest) ->
         case scanDoubleQuoted rest of
           Just (inner, "") -> unescapeBasic (T.pack inner)
           _                -> s
       ('\'' : rest) ->
         case break (== '\'') rest of
           (inner, ['\'']) -> T.pack inner
           _               -> s
       _ -> s
  where
    scanDoubleQuoted :: String -> Maybe (String, String)
    scanDoubleQuoted = go []
      where
        go _   []              = Nothing
        go acc ('\\' : c : cs) = go (c : '\\' : acc) cs
        go acc ('"' : cs)      = Just (reverse acc, cs)
        go acc (c : cs)        = go (c : acc) cs

-- ---------------------------------------------------------------------------
-- Multi-ecosystem manifest parsers
-- ---------------------------------------------------------------------------

data CargoSection
  = CargoSecRoot
  | CargoSecPackage
  | CargoSecDeps Bool
  | CargoSecNamedDep Bool Text
  | CargoSecOther
  deriving (Eq, Show)

-- | Parse a Rust @Cargo.toml@ manifest for @[package]@ metadata and local
-- @path@ dependencies under @[dependencies]@, @[dev-dependencies]@,
-- @[build-dependencies]@, and their @[dependencies.<name>]@ subtables.
parseCargoToml :: Text -> HManifest
parseCargoToml input =
  let (_, mf) = foldl' step (CargoSecRoot, emptyManifest) (splitLines input)
  in mf { mfDeps = reverse (mfDeps mf) }
  where
    step :: (CargoSection, HManifest) -> Text -> (CargoSection, HManifest)
    step (sec, mf) rawLine =
      let line = T.strip (stripTomlComment rawLine)
      in if T.null line
           then (sec, mf)
           else case parseCargoSectionHeader line of
             Just nextSec -> (nextSec, mf)
             Nothing ->
               case parseKeyValue line of
                 Nothing     -> (sec, mf)
                 Just (k, v) -> (sec, applyCargoKV sec k v mf)

parseCargoSectionHeader :: Text -> Maybe CargoSection
parseCargoSectionHeader line
  | T.isPrefixOf "[" line && T.isSuffixOf "]" line && not (T.isPrefixOf "[[" line) =
      let rawInner = T.strip (T.drop 1 (T.dropEnd 1 line))
          lowInner = T.toLower rawInner
      in Just $
           case lowInner of
             "package"            -> CargoSecPackage
             "dependencies"       -> CargoSecDeps False
             "dev-dependencies"   -> CargoSecDeps True
             "build-dependencies" -> CargoSecDeps False
             _ ->
               case parseNamedDepHeader rawInner lowInner of
                 Just sec -> sec
                 Nothing  -> CargoSecOther
  | otherwise = Nothing
  where
    parseNamedDepHeader :: Text -> Text -> Maybe CargoSection
    parseNamedDepHeader raw low
      | T.isPrefixOf "dependencies." low =
          mkNamed False (T.drop 13 raw)
      | T.isPrefixOf "dev-dependencies." low =
          mkNamed True (T.drop 17 raw)
      | T.isPrefixOf "build-dependencies." low =
          mkNamed False (T.drop 19 raw)
      | otherwise = Nothing

    mkNamed :: Bool -> Text -> Maybe CargoSection
    mkNamed isDev rest =
      let trimmed = T.strip rest
          nm = unquoteKey trimmed
      in if T.null nm || (isNothingQuoted trimmed && T.any (== '.') trimmed)
           then Nothing
           else Just (CargoSecNamedDep isDev nm)

    isNothingQuoted :: Text -> Bool
    isNothingQuoted t =
      case parseTomlString t of
        Just _  -> False
        Nothing -> True

applyCargoKV :: CargoSection -> Text -> Text -> HManifest -> HManifest
applyCargoKV sec key val mf =
  case sec of
    CargoSecPackage -> applyMetaField key val mf
    CargoSecDeps isDev ->
      case extractInlinePathDep val of
        Just p  -> mf { mfDeps = ManifestDep key (DepLocalPath (T.unpack p)) isDev : mfDeps mf }
        Nothing -> mf
    CargoSecNamedDep isDev depNm ->
      if key == "path"
        then case parseTomlString val of
               Just p  -> mf { mfDeps = ManifestDep depNm (DepLocalPath (T.unpack p)) isDev : mfDeps mf }
               Nothing -> mf
        else mf
    CargoSecRoot  -> mf
    CargoSecOther -> mf

applyMetaField :: Text -> Text -> HManifest -> HManifest
applyMetaField key val mf =
  case key of
    "name"    -> maybe mf (\s -> mf { mfName = Just s }) (parseTomlString val)
    "version" -> maybe mf (\s -> mf { mfVersion = Just s }) (parseTomlString val)
    "license" -> maybe mf (\s -> mf { mfLicense = Just s }) (parseTomlString val)
    _         -> mf

extractInlinePathDep :: Text -> Maybe Text
extractInlinePathDep raw =
  let v = T.strip raw
  in if T.isPrefixOf "{" v && T.isSuffixOf "}" v
       then
         let inner = T.drop 1 (T.dropEnd 1 v)
             pairs = [ kv | chunk <- splitTopLevelCommas inner
                          , Just kv <- [parseKeyValue (T.strip chunk)]
                     ]
         in lookup "path" pairs >>= parseTomlString
       else Nothing

-- | Parse a Go @go.mod@ manifest, extracting the last segment of @module@ as
-- 'mfName' and local @replace@ directives whose targets start with @.@, @/@,
-- or a Windows drive letter (@X:/@ or @X:\\@).
parseGoMod :: Text -> HManifest
parseGoMod input =
  let (_, mf) = foldl' step (False, emptyManifest) (splitLines input)
  in mf { mfDeps = reverse (mfDeps mf) }
  where
    step :: (Bool, HManifest) -> Text -> (Bool, HManifest)
    step (inReplace, mf) rawLine =
      let line = T.strip (stripSlashComment rawLine)
      in if T.null line
           then (inReplace, mf)
           else if inReplace
             then if line == ")"
                    then (False, mf)
                    else (True, applyGoReplace line mf)
             else
               case T.breakOn " " (normalizeTabs line) of
                 (kw, rest) ->
                   let body = T.strip rest
                   in case kw of
                        "module" ->
                          case firstGoToken body of
                            Just (modPath, _) ->
                              let seg = lastPathSegment modPath
                              in (False, if T.null seg then mf else mf { mfName = Just seg })
                            Nothing -> (False, mf)
                        "replace" ->
                          if body == "("
                            then (True, mf)
                            else (False, applyGoReplace body mf)
                        _ -> (False, mf)

    normalizeTabs :: Text -> Text
    normalizeTabs = T.map (\c -> if isSpace c then ' ' else c)

applyGoReplace :: Text -> HManifest -> HManifest
applyGoReplace body mf =
  let (lhs, rhsWithArrow) = T.breakOn "=>" body
  in if T.null rhsWithArrow
       then mf
       else
         let rhs = T.strip (T.drop 2 rhsWithArrow)
         in case (firstGoToken (T.strip lhs), firstGoToken rhs) of
              (Just (oldMod, _), Just (target, trailing))
                | T.null (T.strip trailing) && isLocalGoPath target ->
                    let depNm = lastPathSegment oldMod
                        dep = ManifestDep
                          { depName  = if T.null depNm then oldMod else depNm
                          , depKind  = DepLocalPath (T.unpack target)
                          , depIsDev = False
                          }
                    in mf { mfDeps = dep : mfDeps mf }
              _ -> mf

firstGoToken :: Text -> Maybe (Text, Text)
firstGoToken raw =
  let s = T.stripStart raw
  in case T.unpack s of
       []           -> Nothing
       ('"' : rest) -> scanQuoted [] rest
       _            ->
         let (tok, rest) = T.break isSpace s
         in if T.null tok then Nothing else Just (tok, rest)
  where
    scanQuoted _ [] = Nothing
    scanQuoted acc ('\\' : c : cs) = scanQuoted (c : acc) cs
    scanQuoted acc ('"' : cs) = Just (T.pack (reverse acc), T.pack cs)
    scanQuoted acc (c : cs) = scanQuoted (c : acc) cs

isLocalGoPath :: Text -> Bool
isLocalGoPath t =
  T.isPrefixOf "." t || T.isPrefixOf "/" t || isWindowsDrivePrefix t

isWindowsDrivePrefix :: Text -> Bool
isWindowsDrivePrefix t =
  case T.unpack t of
    (d : ':' : sep : _) -> (isAsciiLower d || isAsciiUpper d) && (sep == '/' || sep == '\\')
    _                   -> False

lastPathSegment :: Text -> Text
lastPathSegment p =
  let trimmed = T.dropWhileEnd (== '/') (T.replace "\\" "/" p)
  in case T.splitOn "/" trimmed of
       [] -> trimmed
       xs -> lastSeg trimmed xs
  where
    lastSeg def []     = def
    lastSeg _   [x]    = x
    lastSeg def (_:xs) = lastSeg def xs

stripSlashComment :: Text -> Text
stripSlashComment txt = T.pack (go False False (T.unpack txt))
  where
    go :: Bool -> Bool -> String -> String
    go _ _ [] = []
    go inD esc (c:cs)
      | esc                 = c : go inD False cs
      | inD && c == '\\'    = c : go True True cs
      | inD && c == '"'     = c : go False False cs
      | not inD && c == '"' = c : go True False cs
      | not inD && c == '/' =
          case cs of
            ('/' : _) -> []
            _         -> c : go False False cs
      | otherwise           = c : go inD False cs

-- Minimal safe recursive-descent JSON reader (zero external dependencies).

data JsonValue
  = JVNull
  | JVBool Bool
  | JVNum Text
  | JVStr Text
  | JVArr [JsonValue]
  | JVObj [(Text, JsonValue)]
  deriving (Eq, Show)

maxJsonDepth :: Int
maxJsonDepth = 128

parseJsonText :: Text -> Maybe JsonValue
parseJsonText raw =
  case parseJsonValue 0 (skipJsonWs (T.unpack (stripBom raw))) of
    Right (val, rest) | null (skipJsonWs rest) -> Just val
    _                                          -> Nothing

skipJsonWs :: String -> String
skipJsonWs = dropWhile (\c -> c == ' ' || c == '\t' || c == '\r' || c == '\n')

parseJsonValue :: Int -> String -> Either Text (JsonValue, String)
parseJsonValue depth input
  | depth > maxJsonDepth = Left "json nesting limit exceeded"
  | otherwise =
      case skipJsonWs input of
        []         -> Left "unexpected end of json"
        ('{' : cs) -> parseJsonObj (depth + 1) (skipJsonWs cs)
        ('[' : cs) -> parseJsonArr (depth + 1) (skipJsonWs cs)
        ('"' : cs) -> do
          (s, rest) <- parseJsonStr cs
          Right (JVStr s, rest)
        ('t':'r':'u':'e':cs)     -> Right (JVBool True, cs)
        ('f':'a':'l':'s':'e':cs) -> Right (JVBool False, cs)
        ('n':'u':'l':'l':cs)     -> Right (JVNull, cs)
        s@(c:_) | c == '-' || (c >= '0' && c <= '9') -> parseJsonNum s
        _ -> Left "invalid json token"

parseJsonObj :: Int -> String -> Either Text (JsonValue, String)
parseJsonObj _ ('}' : cs) = Right (JVObj [], cs)
parseJsonObj depth input = go [] input
  where
    go acc s =
      case skipJsonWs s of
        ('"' : cs) -> do
          (k, r1) <- parseJsonStr cs
          case skipJsonWs r1 of
            (':' : r2) -> do
              (v, r3) <- parseJsonValue depth r2
              case skipJsonWs r3 of
                (',' : r4) -> go ((k, v) : acc) r4
                ('}' : r4) -> Right (JVObj (reverse ((k, v) : acc)), r4)
                _          -> Left "expected ',' or '}' in json object"
            _ -> Left "expected ':' in json object"
        _ -> Left "expected string key in json object"

parseJsonArr :: Int -> String -> Either Text (JsonValue, String)
parseJsonArr _ (']' : cs) = Right (JVArr [], cs)
parseJsonArr depth input = go [] input
  where
    go acc s = do
      (v, r1) <- parseJsonValue depth s
      case skipJsonWs r1 of
        (',' : r2) -> go (v : acc) r2
        (']' : r2) -> Right (JVArr (reverse (v : acc)), r2)
        _          -> Left "expected ',' or ']' in json array"

parseJsonStr :: String -> Either Text (Text, String)
parseJsonStr = go []
  where
    go _ [] = Left "unterminated json string"
    go acc ('"' : cs) = Right (T.pack (reverse acc), cs)
    go acc ('\\' : cs) =
      case cs of
        ('"'  : r) -> go ('"'  : acc) r
        ('\\' : r) -> go ('\\' : acc) r
        ('/'  : r) -> go ('/'  : acc) r
        ('b'  : r) -> go ('\b' : acc) r
        ('f'  : r) -> go ('\f' : acc) r
        ('n'  : r) -> go ('\n' : acc) r
        ('r'  : r) -> go ('\r' : acc) r
        ('t'  : r) -> go ('\t' : acc) r
        ('u'  : r) -> parseUnicodeEsc acc r
        _          -> Left "invalid json escape"
    go acc (c : cs)
      | ord c < 0x20 = Left "unescaped control character in json string"
      | otherwise    = go (c : acc) cs

    parseUnicodeEsc acc s =
      case parseHex4 s of
        Nothing -> Left "invalid \\u escape"
        Just (code, rest)
          | code >= 0xD800 && code <= 0xDBFF ->
              case rest of
                ('\\' : 'u' : r2) ->
                  case parseHex4 r2 of
                    Just (low, rest2) | low >= 0xDC00 && low <= 0xDFFF ->
                      let cp = 0x10000 + ((code - 0xD800) * 0x400) + (low - 0xDC00)
                      in go (chr cp : acc) rest2
                    _ -> go ('\xFFFD' : acc) rest
                _ -> go ('\xFFFD' : acc) rest
          | code >= 0xDC00 && code <= 0xDFFF -> go ('\xFFFD' : acc) rest
          | otherwise -> go (chr code : acc) rest

    parseHex4 (a:b:c:d:rest)
      | all isHexDigit [a, b, c, d] =
          Just ( ((digitToInt a * 16 + digitToInt b) * 16 + digitToInt c) * 16 + digitToInt d
               , rest
               )
    parseHex4 _ = Nothing

parseJsonNum :: String -> Either Text (JsonValue, String)
parseJsonNum s0 = do
  let (sign, s1) = case s0 of
                     ('-' : r) -> ("-", r)
                     _         -> ("", s0)
  (intPart, s2) <- case s1 of
    ('0' : r) -> Right ("0", r)
    (c : r) | c >= '1' && c <= '9' ->
      let (ds, rest) = span (\ch -> ch >= '0' && ch <= '9') r
      in Right (c : ds, rest)
    _ -> Left "invalid json number"
  (fracPart, s3) <- case s2 of
    ('.' : r) ->
      let (ds, rest) = span (\ch -> ch >= '0' && ch <= '9') r
      in if null ds then Left "invalid json fraction" else Right ('.' : ds, rest)
    _ -> Right ("", s2)
  (expPart, s4) <- case s3 of
    (e : r) | e == 'e' || e == 'E' ->
      let (es, r1) = case r of
                       ('+' : rr) -> ("+", rr)
                       ('-' : rr) -> ("-", rr)
                       _          -> ("", r)
          (ds, rest) = span (\ch -> ch >= '0' && ch <= '9') r1
      in if null ds then Left "invalid json exponent" else Right (e : es ++ ds, rest)
    _ -> Right ("", s3)
  Right (JVNum (T.pack (sign ++ intPart ++ fracPart ++ expPart)), s4)

lookupJsonStr :: Text -> [(Text, JsonValue)] -> Maybe Text
lookupJsonStr k kvs =
  case lookup k kvs of
    Just (JVStr s) -> Just s
    _              -> Nothing

lookupJsonObj :: Text -> [(Text, JsonValue)] -> Maybe [(Text, JsonValue)]
lookupJsonObj k kvs =
  case lookup k kvs of
    Just (JVObj o) -> Just o
    _              -> Nothing

-- | Parse a Node @package.json@ manifest for @name@, @version@, @license@, and
-- local @file:@/@link:@ entries under @dependencies@, @devDependencies@,
-- @peerDependencies@, and @optionalDependencies@.
parsePackageJson :: Text -> HManifest
parsePackageJson input =
  case parseJsonText input of
    Just (JVObj kvs) ->
      let depGroups =
            [ ("dependencies", False)
            , ("devDependencies", True)
            , ("peerDependencies", False)
            , ("optionalDependencies", False)
            ]
          deps = concatMap (extractGroup kvs) depGroups
      in emptyManifest
           { mfName    = lookupJsonStr "name" kvs
           , mfVersion = lookupJsonStr "version" kvs
           , mfLicense = lookupJsonStr "license" kvs
           , mfDeps    = deps
           }
    _ -> emptyManifest
  where
    extractGroup :: [(Text, JsonValue)] -> (Text, Bool) -> [ManifestDep]
    extractGroup kvs (secName, isDev) =
      case lookupJsonObj secName kvs of
        Nothing -> []
        Just entries -> mapMaybe (toLocalDep isDev) entries

    toLocalDep :: Bool -> (Text, JsonValue) -> Maybe ManifestDep
    toLocalDep isDev (nm, JVStr spec) =
      let mLocal = T.stripPrefix "file:" spec <|> T.stripPrefix "link:" spec
      in case mLocal of
           Just p | not (T.null (T.strip p)) ->
             Just ManifestDep { depName = nm, depKind = DepLocalPath (T.unpack p), depIsDev = isDev }
           _ -> Nothing
    toLocalDep _ _ = Nothing

-- | Return 'True' iff @package.json@ defines a non-empty @scripts.test@ that
-- is not the default npm stub.
hasPackageJsonTestScript :: Text -> Bool
hasPackageJsonTestScript input =
  case parseJsonText input of
    Just (JVObj kvs) ->
      case lookupJsonObj "scripts" kvs >>= lookupJsonStr "test" of
        Just raw ->
          let s = T.strip raw
          in not (T.null s) && s /= "echo \"Error: no test specified\" && exit 1"
        Nothing -> False
    _ -> False

data PySection
  = PySecRoot
  | PySecProject
  | PySecPoetry
  | PySecOther
  deriving (Eq, Show)

-- | Parse a Python @pyproject.toml@ manifest for @name@, @version@, and
-- @license@ from @[project]@, falling back to @[tool.poetry]@.
parsePyprojectToml :: Text -> HManifest
parsePyprojectToml input =
  let (_, proj, poetry) = foldl' step (PySecRoot, emptyManifest, emptyManifest) (splitLines input)
  in emptyManifest
       { mfName    = mfName proj    <|> mfName poetry
       , mfVersion = mfVersion proj <|> mfVersion poetry
       , mfLicense = mfLicense proj <|> mfLicense poetry
       }
  where
    step :: (PySection, HManifest, HManifest) -> Text -> (PySection, HManifest, HManifest)
    step (sec, proj, poetry) rawLine =
      let line = T.strip (stripTomlComment rawLine)
      in if T.null line
           then (sec, proj, poetry)
           else case parsePySectionHeader line of
             Just nextSec -> (nextSec, proj, poetry)
             Nothing ->
               case parseKeyValue line of
                 Nothing -> (sec, proj, poetry)
                 Just (k, v) ->
                   case sec of
                     PySecProject -> (sec, applyPyField k v proj, poetry)
                     PySecPoetry  -> (sec, proj, applyPyField k v poetry)
                     _            -> (sec, proj, poetry)

    parsePySectionHeader :: Text -> Maybe PySection
    parsePySectionHeader line
      | T.isPrefixOf "[" line && T.isSuffixOf "]" line && not (T.isPrefixOf "[[" line) =
          let inner = T.toLower (T.strip (T.drop 1 (T.dropEnd 1 line)))
          in Just $ case inner of
               "project"     -> PySecProject
               "tool.poetry" -> PySecPoetry
               _             -> PySecOther
      | otherwise = Nothing

    applyPyField :: Text -> Text -> HManifest -> HManifest
    applyPyField "license" val mf =
      let mStr = parseTomlString val <|> extractLicenseText val
      in maybe mf (\s -> mf { mfLicense = Just s }) mStr
    applyPyField key val mf = applyMetaField key val mf

    extractLicenseText :: Text -> Maybe Text
    extractLicenseText raw =
      let v = T.strip raw
      in if T.isPrefixOf "{" v && T.isSuffixOf "}" v
           then
             let inner = T.drop 1 (T.dropEnd 1 v)
                 pairs = [ kv | chunk <- splitTopLevelCommas inner
                              , Just kv <- [parseKeyValue (T.strip chunk)]
                         ]
             in lookup "text" pairs >>= parseTomlString
           else Nothing

-- | Parse top-level @name:@, @version:@, and @license:@ fields from a Cabal
-- package description file, ignoring @--@ comments and indented stanza fields.
parseCabalFile :: Text -> HManifest
parseCabalFile = go emptyManifest . splitLines
  where
    go :: HManifest -> [Text] -> HManifest
    go mf [] = mf
    go mf (rawLine : rest) =
      case T.uncons rawLine of
        Nothing -> go mf rest
        Just (c, _)
          | isSpace c -> go mf rest
          | T.isPrefixOf "--" rawLine -> go mf rest
          | otherwise ->
              let (lhs, rhs) = T.breakOn ":" rawLine
              in if T.null rhs
                   then mf -- First top-level stanza header ends package properties.
                   else
                     let k = T.toLower (T.strip lhs)
                         v = T.strip (T.drop 1 rhs)
                         mf' = if T.null v
                                 then mf
                                 else case k of
                                   "name"    -> mf { mfName = Just v }
                                   "version" -> mf { mfVersion = Just v }
                                   "license" -> mf { mfLicense = Just v }
                                   _         -> mf
                     in go mf' rest

-- | Return 'True' iff a @.cabal@ file declares a top-level @test-suite <name>@
-- stanza, ignoring comments and indented lines.
hasCabalTestSuite :: Text -> Bool
hasCabalTestSuite = any isTestSuiteStanza . splitLines
  where
    isTestSuiteStanza :: Text -> Bool
    isTestSuiteStanza line =
      case T.uncons line of
        Nothing -> False
        Just (c, _)
          | isSpace c || T.isPrefixOf "--" line -> False
          | otherwise ->
              case T.words line of
                (kw : nm : _) -> T.toLower kw == "test-suite" && not (T.null nm)
                _             -> False

data ZonCtx
  = ZTop
  | ZDeps
  | ZDep Text
  | ZOther
  deriving (Eq, Show)

-- | Parse a Zig @build.zig.zon@ manifest for @.name@ (string or enum literal),
-- @.version@, and local @.path@ entries inside @.dependencies@.
parseBuildZigZon :: Text -> HManifest
parseBuildZigZon input =
  let cleaned = T.unpack (T.unlines (map stripSlashComment (splitLines input)))
      mf = scanZon [] emptyManifest cleaned
  in mf { mfDeps = reverse (mfDeps mf) }
  where
    scanZon :: [ZonCtx] -> HManifest -> String -> HManifest
    scanZon _ mf [] = mf
    scanZon stack mf (c:cs)
      | isSpace c = scanZon stack mf cs
      | c == '"' =
          case parseZigStr cs of
            Just (_, rest) -> scanZon stack mf rest
            Nothing        -> mf
      | c == '}' =
          case stack of
            (_:st) -> scanZon st mf cs
            []     -> scanZon [] mf cs
      | c == '.' && startsWithBrace cs =
          let nextCtx = case stack of
                          [] -> ZTop
                          _  -> ZOther
          in scanZon (nextCtx : stack) mf (drop 1 cs)
      | c == '.' =
          case parseZonField cs of
            Nothing -> scanZon stack mf cs
            Just (field, afterField) ->
              case dropWhile isSpace afterField of
                ('=' : afterEq) ->
                  let rhs = dropWhile isSpace afterEq
                  in handleZonAssignment stack mf field rhs
                other -> scanZon stack mf other
      | otherwise = scanZon stack mf cs

    handleZonAssignment :: [ZonCtx] -> HManifest -> Text -> String -> HManifest
    handleZonAssignment stack mf field rhs
      | startsWithObjBrace rhs =
          let rest = drop 2 rhs
              nextCtx = case stack of
                (ZTop : _)  | field == "dependencies" -> ZDeps
                (ZDeps : _)                           -> ZDep field
                _                                     -> ZOther
          in scanZon (nextCtx : stack) mf rest
      | otherwise =
          case rhs of
            ('"' : strRest) ->
              case parseZigStr strRest of
                Nothing -> mf
                Just (val, afterVal) ->
                  let mf' = applyZonStr stack field val mf
                  in scanZon stack mf' afterVal
            ('.' : enumRest) ->
              case parseZonField enumRest of
                Just (enumNm, afterVal) ->
                  let mf' = case stack of
                              (ZTop : _) | field == "name" -> mf { mfName = Just enumNm }
                              _                            -> mf
                  in scanZon stack mf' afterVal
                Nothing -> scanZon stack mf rhs
            _ -> scanZon stack mf rhs

    applyZonStr :: [ZonCtx] -> Text -> Text -> HManifest -> HManifest
    applyZonStr (ZTop : _) "name"    val mf = mf { mfName = Just val }
    applyZonStr (ZTop : _) "version" val mf = mf { mfVersion = Just val }
    applyZonStr (ZDep depNm : _) "path" val mf =
      mf { mfDeps = ManifestDep depNm (DepLocalPath (T.unpack val)) False : mfDeps mf }
    applyZonStr _ _ _ mf = mf

    startsWithBrace :: String -> Bool
    startsWithBrace ('{' : _) = True
    startsWithBrace _         = False

    startsWithObjBrace :: String -> Bool
    startsWithObjBrace ('.' : '{' : _) = True
    startsWithObjBrace _               = False

    parseZonField :: String -> Maybe (Text, String)
    parseZonField ('@' : '"' : rest) = parseZigStr rest
    parseZonField s =
      let (ident, rest) = span (\ch -> isAlphaNum ch || ch == '_' || ch == '-') s
      in if null ident then Nothing else Just (T.pack ident, rest)

    parseZigStr :: String -> Maybe (Text, String)
    parseZigStr = go []
      where
        go _ []                = Nothing
        go acc ('"' : cs)      = Just (T.pack (reverse acc), cs)
        go acc ('\\' : c : cs) =
          let ch = case c of
                     'n'  -> '\n'
                     'r'  -> '\r'
                     't'  -> '\t'
                     '"'  -> '"'
                     '\\' -> '\\'
                     _    -> c
          in go (ch : acc) cs
        go _ ['\\']            = Nothing
        go acc (c : cs)        = go (c : acc) cs

-- ---------------------------------------------------------------------------
-- Quote-aware command-line splitter (no shell invocation)
-- ---------------------------------------------------------------------------

-- | Split a command string directly into @(executable, args)@ without invoking
-- a shell. Supports single quotes (literal), double quotes, and backslash
-- escapes outside single quotes. Returns 'Nothing' for empty commands, empty
-- executable names, unbalanced quotes, or trailing escapes.
splitCommandLine :: Text -> Maybe (FilePath, [String])
splitCommandLine raw =
  goSkip (T.unpack raw) [] >>= \tokens ->
    case tokens of
      (exe : args) | not (null exe) -> Just (exe, args)
      _                             -> Nothing
  where
    goSkip :: String -> [String] -> Maybe [String]
    goSkip [] acc = Just (reverse acc)
    goSkip (c:cs) acc
      | isSpace c = goSkip cs acc
      | otherwise = goTok ModeUnquoted [] (c:cs) acc

    goTok :: QuoteMode -> String -> String -> [String] -> Maybe [String]
    goTok ModeUnquoted cur [] acc = Just (reverse (reverse cur : acc))
    goTok ModeSingle   _   [] _   = Nothing
    goTok ModeDouble   _   [] _   = Nothing
    goTok ModeSingle   cur ('\'' : cs) acc = goTok ModeUnquoted cur cs acc
    goTok ModeSingle   cur (c : cs)    acc = goTok ModeSingle (c : cur) cs acc
    goTok ModeDouble   cur ('"' : cs)  acc = goTok ModeUnquoted cur cs acc
    goTok ModeDouble   cur ('\\' : c : cs) acc = goTok ModeDouble (c : cur) cs acc
    goTok ModeDouble   _   ['\\']      _   = Nothing
    goTok ModeDouble   cur (c : cs)    acc = goTok ModeDouble (c : cur) cs acc
    goTok ModeUnquoted cur ('\'' : cs) acc = goTok ModeSingle cur cs acc
    goTok ModeUnquoted cur ('"' : cs)  acc = goTok ModeDouble cur cs acc
    goTok ModeUnquoted cur ('\\' : c : cs) acc = goTok ModeUnquoted (c : cur) cs acc
    goTok ModeUnquoted _   ['\\']      _   = Nothing
    goTok ModeUnquoted cur (c : cs)    acc
      | isSpace c = goSkip cs (reverse cur : acc)
      | otherwise = goTok ModeUnquoted (c : cur) cs acc

data QuoteMode
  = ModeUnquoted
  | ModeSingle
  | ModeDouble
  deriving (Eq, Show)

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

data ConfSection
  = ConfSecRoot
  | ConfSecSkip
  | ConfSecTimeout
  | ConfSecCommands
  | ConfSecDeps
  | ConfSecIgnore
  | ConfSecTools
  | ConfSecOther
  deriving (Eq, Show)

-- | Parse optional @.ripple.conf@ workspace configuration supporting flat
-- @key = value@ settings (@jobs@, @timeout@, @timeout.<repo>@,
-- @cmd.<repo>@/@command.<repo>@, @deps.<repo>@/@depends.<repo>@,
-- @include_compiler@, @nested@, @check_changelog@, @skip@, @ignore@, @tools@),
-- and optional @[skip]@, @[timeout]@/@[timeouts]@,
-- @[commands]@/@[command]@/@[test]@, @[deps]@/@[depends]@, @[ignore]@, and
-- @[tools]@ sections.
parseWorkspaceConfig :: Text -> WorkspaceConfig
parseWorkspaceConfig input =
  let (_, cfg) = foldl' step (ConfSecRoot, defaultWorkspaceConfig) (splitLines input)
  in cfg
       { wcSkip   = reverse (wcSkip cfg)
       , wcIgnore = reverse (wcIgnore cfg)
       , wcTools  = reverse (wcTools cfg)
       }
  where
    step :: (ConfSection, WorkspaceConfig) -> Text -> (ConfSection, WorkspaceConfig)
    step (sec, cfg) rawLine =
      let line = T.strip (stripTomlComment rawLine)
      in if T.null line
           then (sec, cfg)
           else if T.isPrefixOf "[" line && T.isSuffixOf "]" line && not (T.isPrefixOf "[[" line)
             then
               let hdr = T.toLower (T.strip (T.drop 1 (T.dropEnd 1 line)))
                   nextSec = case hdr of
                     "skip"     -> ConfSecSkip
                     "timeout"  -> ConfSecTimeout
                     "timeouts" -> ConfSecTimeout
                     "commands" -> ConfSecCommands
                     "command"  -> ConfSecCommands
                     "test"     -> ConfSecCommands
                     "deps"     -> ConfSecDeps
                     "depends"  -> ConfSecDeps
                     "ignore"   -> ConfSecIgnore
                     "tools"    -> ConfSecTools
                     _          -> ConfSecOther
               in (nextSec, cfg)
             else case sec of
               ConfSecSkip ->
                 (sec, applyListEntry (\xs c -> c { wcSkip = xs ++ wcSkip c }) normalizeRepoId line cfg)
               ConfSecIgnore ->
                 (sec, applyListEntry (\xs c -> c { wcIgnore = xs ++ wcIgnore c }) normalizeRepoId line cfg)
               ConfSecTools ->
                 (sec, applyListEntry (\xs c -> c { wcTools = xs ++ wcTools c }) T.strip line cfg)
               ConfSecTimeout ->
                 case parseKeyValue line of
                   Just (k, v) -> (sec, applyRepoTimeout k v cfg)
                   Nothing     -> (sec, cfg)
               ConfSecCommands ->
                 case parseKeyValue line of
                   Just (k, v) -> (sec, applyRepoCommand k v cfg)
                   Nothing     -> (sec, cfg)
               ConfSecDeps ->
                 case parseKeyValue line of
                   Just (k, v) -> (sec, applyRepoDeps k v cfg)
                   Nothing     -> (sec, cfg)
               ConfSecRoot ->
                 case parseKeyValue line of
                   Nothing     -> (sec, cfg)
                   Just (k, v) -> (sec, applyConfKV k v cfg)
               ConfSecOther -> (sec, cfg)

    applyListEntry
      :: ([Text] -> WorkspaceConfig -> WorkspaceConfig)
      -> (Text -> Text)
      -> Text
      -> WorkspaceConfig
      -> WorkspaceConfig
    applyListEntry setter norm line cfg =
      case parseKeyValue line of
        Just (k, v) ->
          if parseBoolDefault True v
            then
              let item = norm k
              in if T.null item then cfg else setter [item] cfg
            else cfg
        Nothing ->
          let item = norm (fromMaybe line (parseTomlString line))
          in if isValidRepoToken item then setter [item] cfg else cfg

    applyConfKV :: Text -> Text -> WorkspaceConfig -> WorkspaceConfig
    applyConfKV rawKey v cfg =
      let lk = T.toLower rawKey
      in case lk of
           "jobs" ->
             case parsePositiveConfInt v of
               Just n  -> cfg { wcJobs = Just n }
               Nothing -> cfg
           "timeout" ->
             case parsePositiveConfInt v of
               Just n  -> cfg { wcTimeout = Just n }
               Nothing -> cfg
           "include_compiler" ->
             cfg { wcIncludeCompiler = parseBool v }
           "include-compiler" ->
             cfg { wcIncludeCompiler = parseBool v }
           "nested" ->
             cfg { wcNested = parseBool v }
           "check_changelog" ->
             cfg { wcCheckChangelog = parseBool v }
           "check-changelog" ->
             cfg { wcCheckChangelog = parseBool v }
           "skip" ->
             let items = parseConfCsv normalizeRepoId v
             in cfg { wcSkip = reverse items ++ wcSkip cfg }
           "ignore" ->
             let items = parseConfCsv normalizeRepoId v
             in cfg { wcIgnore = reverse items ++ wcIgnore cfg }
           "tools" ->
             let items = parseConfCsv T.strip v
             in cfg { wcTools = reverse items ++ wcTools cfg }
           _
             | T.isPrefixOf "timeout." lk ->
                 applyRepoTimeout (unquoteKey (T.strip (T.drop 8 rawKey))) v cfg
             | T.isPrefixOf "cmd." lk ->
                 applyRepoCommand (unquoteKey (T.strip (T.drop 4 rawKey))) v cfg
             | T.isPrefixOf "command." lk ->
                 applyRepoCommand (unquoteKey (T.strip (T.drop 8 rawKey))) v cfg
             | T.isPrefixOf "deps." lk ->
                 applyRepoDeps (unquoteKey (T.strip (T.drop 5 rawKey))) v cfg
             | T.isPrefixOf "depends." lk ->
                 applyRepoDeps (unquoteKey (T.strip (T.drop 8 rawKey))) v cfg
             | otherwise -> cfg

    parseConfCsv :: (Text -> Text) -> Text -> [Text]
    parseConfCsv norm v =
      [ s | rawItem <- T.splitOn "," (unwrapSingleTomlString v)
          , let s = norm rawItem
          , not (T.null s)
      ]

    applyRepoTimeout :: Text -> Text -> WorkspaceConfig -> WorkspaceConfig
    applyRepoTimeout rawRepo rawVal cfg =
      let repo = normalizeRepoId rawRepo
      in if T.null repo
           then cfg
           else case parsePositiveConfInt rawVal of
                  Just secs -> cfg { wcRepoTimeouts = Map.insert repo secs (wcRepoTimeouts cfg) }
                  Nothing   -> cfg

    applyRepoCommand :: Text -> Text -> WorkspaceConfig -> WorkspaceConfig
    applyRepoCommand rawRepo rawVal cfg =
      let repo = normalizeRepoId rawRepo
          cmd  = T.strip (unwrapSingleTomlString rawVal)
      in if T.null repo
           then cfg
           else cfg { wcRepoCommands = Map.insert repo cmd (wcRepoCommands cfg) }

    applyRepoDeps :: Text -> Text -> WorkspaceConfig -> WorkspaceConfig
    applyRepoDeps rawRepo rawVal cfg =
      let repo = normalizeRepoId rawRepo
          deps = parseConfCsv normalizeRepoId rawVal
      in if T.null repo
           then cfg
           else cfg { wcRepoDeps = Map.insert repo deps (wcRepoDeps cfg) }

parsePositiveConfInt :: Text -> Maybe Int
parsePositiveConfInt raw =
  let unwrapped = T.strip (fromMaybe raw (parseTomlString raw))
  in case readMaybe (T.unpack unwrapped) of
       Just n | n > 0 -> Just n
       _              -> Nothing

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
