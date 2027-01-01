{-# LANGUAGE CPP #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Cross-platform OS abstraction layer for process-group isolation, timeout
-- process-tree teardown, Make executable discovery, ANSI terminal color
-- detection, and CRLF/path normalization across Linux, FreeBSD, macOS, and
-- Windows.
module Ripple.Platform
  ( hostOs
  , hostArch
  , hostPlatformLabel
  , isWindowsHost
  , makeCandidatesForOs
  , selectMakeCommand
  , resolveMakeCommand
  , shouldUseColor
  , detectColorSupport
  , prepareSubprocess
  , terminateProcessTree
  , stripBom
  , stripCR
  , splitLines
  , normalizeNewlines
  , normalizePathText
  , normalizeRepoId
  , toDisplayPath
  , toNativePath
  , formatCommandLabel
  , failTestMakefileRecipe
  , slowTestMakefileRecipe
  ) where

import Control.Exception (IOException, catch)
import Data.Char (isSpace)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import System.Directory (findExecutable)
import System.Environment (lookupEnv)
import System.FilePath (pathSeparator)
import System.IO (hIsTerminalDevice, stdout)
import qualified System.Info as Info
import System.Process
  ( CreateProcess
  , ProcessHandle
  , getPid
  , terminateProcess
  )

#ifdef mingw32_HOST_OS
import Control.Monad (unless)
import System.Exit (ExitCode (..))
import System.Process (proc, readCreateProcessWithExitCode)
#else
import Control.Concurrent (threadDelay)
import Control.Monad (forM_)
import System.Posix.Signals (sigKILL, sigTERM, signalProcessGroup)
import System.Process (CreateProcess (create_group))
#endif

-- | Host operating system identifier reported by 'System.Info.os'.
hostOs :: Text
hostOs = T.pack Info.os

-- | Host CPU architecture reported by 'System.Info.arch'.
hostArch :: Text
hostArch = T.pack Info.arch

-- | Compact @os/arch@ label (for example @\"linux/x86_64\"@ or
-- @\"freebsd/amd64\"@).
hostPlatformLabel :: Text
hostPlatformLabel = hostOs <> "/" <> hostArch

-- | 'True' when compiled for native Windows (@mingw32_HOST_OS@).
isWindowsHost :: Bool
#ifdef mingw32_HOST_OS
isWindowsHost = True
#else
isWindowsHost = False
#endif

-- | Ordered candidate Make executables for a given 'System.Info.os' string.
-- BSD systems prefer GNU Make (@gmake@) ahead of system @make@ because H
-- repository Makefiles rely on GNU Make syntax. Windows probes @make@,
-- @mingw32-make@, and @gmake@ in order.
makeCandidatesForOs :: String -> [FilePath]
makeCandidatesForOs osName =
  case osName of
    "freebsd"   -> ["gmake", "make"]
    "openbsd"   -> ["gmake", "make"]
    "netbsd"    -> ["gmake", "make"]
    "dragonfly" -> ["gmake", "make"]
    "mingw32"   -> ["make", "mingw32-make", "gmake"]
    _           -> ["make", "gmake"]

-- | Pure selection helper picking the first available candidate Make command
-- for @osName@, falling back to @\"make\"@ when none are present.
selectMakeCommand :: String -> (FilePath -> Bool) -> FilePath
selectMakeCommand osName isAvailable =
  case filter isAvailable (makeCandidatesForOs osName) of
    (chosen : _) -> chosen
    []           -> "make"

-- | Resolve the preferred Make executable on the current host by probing
-- @$PATH@ via 'System.Directory.findExecutable' (which automatically resolves
-- @.exe@ extensions on Windows).
resolveMakeCommand :: IO FilePath
resolveMakeCommand = go (makeCandidatesForOs Info.os)
  where
    go :: [FilePath] -> IO FilePath
    go [] = pure "make"
    go (cand : rest) = do
      mFound <- findExecutable cand
      case mFound of
        Just _  -> pure cand
        Nothing -> go rest

-- | Pure ANSI color decision respecting @--no-color@, non-empty @NO_COLOR@,
-- @TERM=dumb@, and TTY detection on stdout.
shouldUseColor
  :: Bool         -- ^ Explicit @--no-color@ flag
  -> Maybe String -- ^ @NO_COLOR@ environment value
  -> Maybe String -- ^ @TERM@ environment value
  -> Bool         -- ^ Whether stdout is a terminal device
  -> Bool
shouldUseColor noColorFlag mNoColor mTerm isTty
  | noColorFlag            = False
  | isNonEmptyEnv mNoColor = False
  | isDumbTerm mTerm       = False
  | otherwise              = isTty
  where
    isNonEmptyEnv :: Maybe String -> Bool
    isNonEmptyEnv (Just v) = not (null v)
    isNonEmptyEnv Nothing  = False

    isDumbTerm :: Maybe String -> Bool
    isDumbTerm (Just v) = T.toLower (T.strip (T.pack v)) == "dumb"
    isDumbTerm Nothing  = False

-- | Detect whether ANSI terminal colors should be enabled for stdout.
detectColorSupport :: Bool -> IO Bool
detectColorSupport noColorFlag
  | noColorFlag = pure False
  | otherwise = do
      mNoColor <- lookupEnv "NO_COLOR"
      mTerm    <- lookupEnv "TERM"
      isTty    <- hIsTerminalDevice stdout `catch` (\(_ :: IOException) -> pure False)
      pure (shouldUseColor False mNoColor mTerm isTty)

-- | Configure subprocess creation options for process-tree teardown.
-- POSIX hosts place each child in its own process group so timeouts can signal
-- the entire group cleanly.
prepareSubprocess :: CreateProcess -> CreateProcess
#ifdef mingw32_HOST_OS
prepareSubprocess cp = cp
#else
prepareSubprocess cp = cp { create_group = True }
#endif

-- | Terminate a subprocess and any child processes it spawned.
-- POSIX hosts send @SIGTERM@ followed by @SIGKILL@ to the child process group
-- before falling back to 'terminateProcess'. Windows hosts invoke
-- @taskkill /T /F /PID <pid>@ and fall back to 'terminateProcess' on failure.
terminateProcessTree :: ProcessHandle -> IO ()
#ifdef mingw32_HOST_OS
terminateProcessTree ph = do
  mPid <- getPid ph
  killed <- case mPid of
    Nothing -> pure False
    Just pid ->
      (do
        let cp = proc "taskkill" ["/T", "/F", "/PID", show pid]
        (code, _out, _err) <- readCreateProcessWithExitCode cp ""
        pure (code == ExitSuccess)
      ) `catch` (\(_ :: IOException) -> pure False)
  unless killed $
    terminateProcess ph `catch` (\(_ :: IOException) -> pure ())
#else
terminateProcessTree ph = do
  mPid <- getPid ph
  forM_ mPid $ \pid -> do
    signalProcessGroup sigTERM pid `catch` (\(_ :: IOException) -> pure ())
    threadDelay 150000
    signalProcessGroup sigKILL pid `catch` (\(_ :: IOException) -> pure ())
  terminateProcess ph `catch` (\(_ :: IOException) -> pure ())
#endif

-- | Strip a leading UTF-8 BOM (@U+FEFF@) if present.
stripBom :: Text -> Text
stripBom txt = fromMaybe txt (T.stripPrefix "\xFEFF" txt)

-- | Strip a trailing carriage return (@\\r@) from a line.
stripCR :: Text -> Text
stripCR line = fromMaybe line (T.stripSuffix "\r" line)

-- | Split text into lines, handling both LF (@\\n@) and CRLF (@\\r\\n@) line
-- endings and stripping any leading UTF-8 BOM.
splitLines :: Text -> [Text]
splitLines = map stripCR . T.lines . stripBom

-- | Normalize CRLF (@\\r\\n@) and stray CR (@\\r@) line endings to LF.
normalizeNewlines :: Text -> Text
normalizeNewlines = T.replace "\r" "\n" . T.replace "\r\n" "\n" . stripBom

-- | Replace backslashes with forward slashes in a text path.
normalizePathText :: Text -> Text
normalizePathText = T.replace "\\" "/"

-- | Normalize a repository selector or ID to forward slashes with any trailing
-- slashes removed.
normalizeRepoId :: Text -> Text
normalizeRepoId = T.dropWhileEnd (== '/') . normalizePathText . T.strip

-- | Format a filesystem path using forward slashes for cross-OS display and
-- structured JSON output.
toDisplayPath :: FilePath -> Text
toDisplayPath = normalizePathText . T.pack

-- | Convert a forward-slash path to the native host separator before OS
-- filesystem checks.
toNativePath :: FilePath -> FilePath
toNativePath p
  | pathSeparator == '/' = p
  | otherwise = map (\c -> if c == '/' then pathSeparator else c) p

-- | Format an executable and argument list for display, quoting arguments that
-- are empty or contain whitespace.
formatCommandLabel :: FilePath -> [String] -> Text
formatCommandLabel exe args =
  T.unwords (map quoteArg (exe : args))
  where
    quoteArg :: String -> Text
    quoteArg s
      | null s || any isSpace s =
          "\"" <> T.replace "\"" "\\\"" (T.replace "\\" "\\\\" (T.pack s)) <> "\""
      | otherwise = T.pack s

-- | Portable @Makefile@ @test:@ recipe that prints @failing_stderr@ to stderr
-- and exits with code 2 under both POSIX shells and Windows @cmd.exe@.
failTestMakefileRecipe :: Text
failTestMakefileRecipe = "test:\n\t@(echo failing_stderr 1>&2) && exit 2\n"

-- | Portable @Makefile@ @test:@ recipe that delays roughly 5 seconds on both
-- POSIX and Windows hosts for timeout verification.
slowTestMakefileRecipe :: Text
#ifdef mingw32_HOST_OS
slowTestMakefileRecipe = "test:\n\t@ping -n 6 127.0.0.1\n"
#else
slowTestMakefileRecipe = "test:\n\t@sleep 5\n"
#endif
