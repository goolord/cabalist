{-# LANGUAGE CPP #-}

-- | cabalist: a GUI for making Hackage releases of the Cabal packages in a
-- git repository, monorepos included.
--
-- @cabalist [--dry-run] [DIRECTORY]@ opens the repository containing
-- DIRECTORY, or else the current directory's, or else the one opened last.
-- @--selftest DIR@ drives the window headlessly against a throwaway
-- repository and saves screenshots to DIR; @--screenshot OUT.bmp DIRECTORY@
-- saves one of a repository of your own.
module Main (main) where

import Cabalist.Git (gitTopLevel)
import Control.Exception (IOException, try)
import Control.Monad (void)
import Data.List (isPrefixOf)
import Data.Maybe (fromMaybe)
import Data.Version (showVersion)
import Gui.SelfTest (screenshot, selfTest)
import Gui.State (AppState (..), lastRepo, newEnv, readState, userSettingsFile)
import Gui.Style (appTheme)
import Gui.View (appView, newViewCache)
import NanoUI (Size (..), WindowSettings (..), defaultWindowSettings)
import NanoUI.Backend.Sdl (NanoUIFont (..), SdlOptions (..), defaultSdlOptions, runSdlApp)
import Paths_cabalist qualified as Paths
import System.Directory (doesDirectoryExist, getCurrentDirectory)
import System.Environment (getArgs)
import System.Exit (exitFailure, exitSuccess)
import System.IO (BufferMode (..), hPutStrLn, hSetBuffering, hSetEncoding, stderr, stdout, utf8)

#ifdef mingw32_HOST_OS
foreign import ccall unsafe "cabalist_detach_own_console"
  detachOwnConsole :: IO ()
#else
detachOwnConsole :: IO ()
detachOwnConsole = pure ()
#endif

windowOptions :: SdlOptions
windowOptions =
  defaultSdlOptions
    { sdlWindowSettings =
        defaultWindowSettings
          { wsTitle = "cabalist"
          , wsSize = Size 1500 1000
          , wsMinSize = Just (Size 860 560)
          , wsExitOnCloseRequest = False
          }
    , sdlAppTheme = Just appTheme
    , sdlAppFont = FontSearch ["SegUIVar", "Segoe UI", "Inter", "Cantarell", "Helvetica Neue"]
    , sdlAppMonoFont = FontSearch ["Cascadia Mono", "Consolas", "JetBrains Mono", "DejaVu Sans Mono", "Menlo"]
    , sdlAppFontSize = 16
    }

data Command
  = CmdHelp
  | CmdVersion
  | CmdSelfTest !FilePath
  | CmdScreenshot !FilePath !FilePath
  | CmdGui !Bool !(Maybe FilePath)

usageText :: String
usageText =
  unlines
    [ "cabalist " <> showVersion Paths.version <> " - a GUI for making Hackage releases"
    , ""
    , "Usage:"
    , "  cabalist [--dry-run] [DIRECTORY]"
    , "  cabalist --screenshot OUT.bmp DIRECTORY"
    , "  cabalist --selftest DIR"
    , ""
    , "Options:"
    , "  -n, --dry-run                 Log uploads and pushes instead of running them"
    , "      --screenshot OUT DIR      Render a headless screenshot of DIR to OUT"
    , "      --selftest DIR            Run headless UI self-test and save shots to DIR"
    , "  -V, --version                 Show version information and exit"
    , "  -h, --help                    Show this help message and exit"
    , ""
    , "If DIRECTORY is omitted, cabalist opens the current directory's git repository,"
    , "or else the repository opened last."
    ]

parseArgs :: [String] -> Either String Command
parseArgs = \case
  ["-h"] -> Right CmdHelp
  ["--help"] -> Right CmdHelp
  ["-V"] -> Right CmdVersion
  ["--version"] -> Right CmdVersion
  ["--selftest", dir] -> Right (CmdSelfTest dir)
  ["--selftest"] -> Left "missing directory argument for --selftest"
  ("--selftest" : _) -> Left "expected exactly one directory argument for --selftest"
  ["--screenshot", out, dir] -> Right (CmdScreenshot out dir)
  ("--screenshot" : _) -> Left "expected OUT.bmp and DIRECTORY arguments for --screenshot"
  args -> parseGui False Nothing args
  where
    parseGui dry mDir = \case
      [] -> Right (CmdGui dry mDir)
      "-h" : _ -> Right CmdHelp
      "--help" : _ -> Right CmdHelp
      "-V" : _ -> Right CmdVersion
      "--version" : _ -> Right CmdVersion
      "-n" : rest -> parseGui True mDir rest
      "--dry-run" : rest -> parseGui True mDir rest
      "--" : rest -> parsePositional dry mDir rest
      arg : _ | "-" `isPrefixOf` arg && arg /= "-" ->
        Left ("unknown option: " <> arg)
      arg : rest -> case mDir of
        Nothing -> parseGui dry (Just arg) rest
        Just _ -> Left ("unexpected extra argument: " <> arg)
    parsePositional dry mDir = \case
      [] -> Right (CmdGui dry mDir)
      [arg] -> case mDir of
        Nothing -> Right (CmdGui dry (Just arg))
        Just _ -> Left ("unexpected extra argument: " <> arg)
      _ : extra : _ -> Left ("unexpected extra argument: " <> extra)

main :: IO ()
main = do
  -- Guard stdio setup in case handles are closed when launched detached.
  void (try (hSetBuffering stdout LineBuffering) :: IO (Either IOException ()))
  -- Logs carry ✓ and ✗, which a legacy console code page cannot encode.
  mapM_ (\h -> void (try (hSetEncoding h utf8) :: IO (Either IOException ()))) [stdout, stderr]
  args <- getArgs
  case parseArgs args of
    Left err -> do
      hPutStrLn stderr ("cabalist: " <> err)
      hPutStrLn stderr "Try 'cabalist --help' for more information."
      exitFailure
    Right CmdHelp -> do
      putStr usageText
      exitSuccess
    Right CmdVersion -> do
      putStrLn ("cabalist " <> showVersion Paths.version)
      exitSuccess
    Right (CmdSelfTest dir) ->
      selfTest windowOptions dir
    Right (CmdScreenshot out dir) -> do
      ok <- doesDirectoryExist dir
      if ok
        then screenshot windowOptions dir out
        else hPutStrLn stderr ("cabalist: no such directory: " <> dir) >> exitFailure
    Right (CmdGui dryRun mDir) -> do
      initial <- case mDir of
        Just d -> do
          ok <- doesDirectoryExist d
          if ok then pure d else hPutStrLn stderr ("cabalist: no such directory: " <> d) >> exitFailure
        Nothing -> startingRepo
      detachOwnConsole
      settings <- userSettingsFile
      env <- newEnv (Just settings) dryRun
      cache <- newViewCache initial
      scale <- stUiScale <$> readState env
      runSdlApp windowOptions {sdlAppUiScale = scale} (appView env cache)

-- | The current directory's repository if there is one, else the repository
-- opened last, else nothing.
startingRepo :: IO FilePath
startingRepo = do
  cwd <- getCurrentDirectory
  here <- gitTopLevel cwd
  case here of
    Just root -> pure root
    Nothing -> fromMaybe "" <$> lastRepo
