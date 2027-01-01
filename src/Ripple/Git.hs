{-# LANGUAGE OverloadedStrings #-}

-- | Git telemetry collection using @git status --porcelain=v2 --branch@,
-- @git describe --tags --long@, and @git log -1@.
module Ripple.Git
  ( collectGitInfo
  , parsePorcelainV2
  , parseDescribeLong
  , parseLastCommitLine
  , compactRelAge
  ) where

import Control.Exception (IOException, catch)
import Data.Char (isHexDigit)
import Data.Text (Text)
import qualified Data.Text as T
import System.Directory (doesPathExist)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.Process (CreateProcess (..), proc, readCreateProcessWithExitCode)
import Text.Read (readMaybe)

import Ripple.Platform (splitLines)
import Ripple.Types

-- | Collect Git metadata for a repository directory. Returns 'emptyGitInfo'
-- when @.git@ is absent.
collectGitInfo :: FilePath -> IO GitInfo
collectGitInfo dir = do
  hasGit <- doesPathExist (dir </> ".git")
  if not hasGit
    then pure emptyGitInfo
    else do
      statusOut <- runGit dir ["status", "--porcelain=v2", "--branch"]
      descOut   <- runGit dir ["describe", "--tags", "--long", "--abbrev=7"]
      logOut    <- runGit dir ["log", "-1", "--format=%ct%x09%cr"]
      let base0 = case statusOut of
                    Just txt -> parsePorcelainV2 txt
                    Nothing  -> emptyGitInfo { giIsGitRepo = True }
          (mTag, mSince) = case descOut >>= parseDescribeLong of
                             Just (t, n) -> (Just t, Just n)
                             Nothing     -> (Nothing, Nothing)
          (mEpoch, mRel) = case logOut >>= parseLastCommitLine of
                             Just (ep, r) -> (Just ep, Just r)
                             Nothing      -> (Nothing, Nothing)
      pure base0
        { giIsGitRepo       = True
        , giLatestTag       = mTag
        , giCommitsSinceTag = mSince
        , giLastCommitEpoch = mEpoch
        , giLastCommitRel   = mRel
        }

runGit :: FilePath -> [String] -> IO (Maybe Text)
runGit dir args =
  (do
    let cp = (proc "git" args) { cwd = Just dir }
    (code, out, _err) <- readCreateProcessWithExitCode cp ""
    case code of
      ExitSuccess -> pure (Just (T.pack out))
      ExitFailure _ -> pure Nothing
  ) `catch` (\(_ :: IOException) -> pure Nothing)

-- | Parse output of @git status --porcelain=v2 --branch@.
parsePorcelainV2 :: Text -> GitInfo
parsePorcelainV2 txt =
  foldl' step (emptyGitInfo { giIsGitRepo = True }) (splitLines txt)
  where
    step :: GitInfo -> Text -> GitInfo
    step gi line
      | Just rest <- T.stripPrefix "# branch.oid " line =
          let oid = T.strip rest
          in if oid == "(initial)" || T.null oid
               then gi
               else gi { giHeadShort = Just (T.take 7 oid) }
      | Just rest <- T.stripPrefix "# branch.head " line =
          let br = T.strip rest
          in if br == "(detached)"
               then gi { giBranch = "(detached)", giDetached = True }
               else gi { giBranch = br, giDetached = False }
      | Just rest <- T.stripPrefix "# branch.ab " line =
          case T.words rest of
            (aTok : bTok : _) ->
              let mAhead  = T.stripPrefix "+" aTok >>= readMaybe . T.unpack
                  mBehind = T.stripPrefix "-" bTok >>= readMaybe . T.unpack
              in gi { giAhead = mAhead, giBehind = mBehind }
            _ -> gi
      | T.isPrefixOf "1 " line || T.isPrefixOf "2 " line =
          case T.unpack (T.take 4 line) of
            (_ : ' ' : x : y : _) ->
              let dc  = giDirty gi
                  dc' = dc
                    { dcStaged   = dcStaged dc + (if x /= '.' then 1 else 0)
                    , dcUnstaged = dcUnstaged dc + (if y /= '.' then 1 else 0)
                    }
              in gi { giDirty = dc' }
            _ -> gi
      | T.isPrefixOf "u " line =
          let dc = giDirty gi
          in gi { giDirty = dc { dcStaged = dcStaged dc + 1, dcUnstaged = dcUnstaged dc + 1 } }
      | T.isPrefixOf "? " line =
          let dc = giDirty gi
          in gi { giDirty = dc { dcUntracked = dcUntracked dc + 1 } }
      | otherwise = gi

-- | Parse output of @git describe --tags --long --abbrev=7@
-- (format @<tag>-<commits>-g<hash>@), supporting tags that contain hyphens.
parseDescribeLong :: Text -> Maybe (Text, Int)
parseDescribeLong raw =
  case filter (not . T.null) (map T.strip (splitLines raw)) of
    [] -> Nothing
    (line : _) ->
      let (beforeG, afterG) = T.breakOnEnd "-g" line
      in if T.null beforeG || T.null afterG || not (T.all isHexDigit afterG)
           then Nothing
           else
             let withoutHash = T.dropEnd 2 beforeG
                 (beforeCount, countTxt) = T.breakOnEnd "-" withoutHash
             in if T.null beforeCount || T.null countTxt
                  then Nothing
                  else do
                    n <- readMaybe (T.unpack countTxt)
                    let tag = T.dropEnd 1 beforeCount
                    if T.null tag || n < 0
                      then Nothing
                      else Just (tag, n)

-- | Parse output of @git log -1 --format=%ct%x09%cr@.
parseLastCommitLine :: Text -> Maybe (Int, Text)
parseLastCommitLine raw =
  case filter (not . T.null) (map T.strip (splitLines raw)) of
    [] -> Nothing
    (line : _) ->
      let (epTxt, rest) = T.breakOn "\t" line
      in if T.null rest
           then Nothing
           else do
             ep <- readMaybe (T.unpack epTxt)
             let rel = T.strip (T.drop 1 rest)
             if T.null rel then Nothing else Just (ep, rel)

-- | Condense Git relative age strings (e.g. @"5 hours ago"@ -> @"5h ago"@)
-- for compact table display.
compactRelAge :: Text -> Text
compactRelAge raw =
  case T.words (T.strip raw) of
    [n, unit, "ago"] -> n <> shortenUnit unit <> " ago"
    [n, unit, "ago,", _, _, "ago"] -> n <> shortenUnit unit <> " ago"
    _ -> T.strip raw
  where
    shortenUnit :: Text -> Text
    shortenUnit u
      | T.isPrefixOf "second" u = "s"
      | T.isPrefixOf "minute" u = "m"
      | T.isPrefixOf "hour"   u = "h"
      | T.isPrefixOf "day"    u = "d"
      | T.isPrefixOf "week"   u = "w"
      | T.isPrefixOf "month"  u = "mo"
      | T.isPrefixOf "year"   u = "y"
      | otherwise               = " " <> u
