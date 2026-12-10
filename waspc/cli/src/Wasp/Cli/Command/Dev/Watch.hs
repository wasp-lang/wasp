module Wasp.Cli.Command.Dev.Watch
  ( watch,
    WatcherEvent (..),
  )
where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (race)
import Control.Concurrent.Chan (Chan, newChan, readChan, writeChan)
import Control.Monad (void)
import Data.List (isPrefixOf, isSuffixOf)
import Data.Maybe (mapMaybe)
import Data.Time.Clock (UTCTime, getCurrentTime)
import StrongPath (Abs, Dir, File', Path', Rel, (</>))
import qualified StrongPath as SP
import System.Directory (canonicalizePath)
import qualified System.FSNotify as FSN
import qualified System.FilePath as FP
import Wasp.Cli.Command.Compile (CompileResult (..), compileIO, describeCompileEnd)
import Wasp.Cli.Console (Console (..))
import Wasp.Cli.Console.Reporter (Reporter (..))
import qualified Wasp.Generator.Common as Wasp.Generator
import Wasp.Project (WaspProjectDir, warnIfDbNeedsMigration)
import Wasp.Project.Common (srcDirInWaspProjectDir)

data WatcherEvent
  = WatchStarted
  | -- | Comes for every file change, also for the ones that don't lead to a
    -- recompile.
    FileChanged UTCTime
  | -- | Comes once per recompile, as soon as the first of its changes arrives.
    RecompileTriggered
  | Recompiled UTCTime [Path' (Rel WaspProjectDir) File'] CompileResult

-- TODO: Idea: Read .gitignore file, and ignore everything from it. This will then also cover the
--   .wasp dir, and users can easily add any custom stuff they want ignored. But, we also have to
--   be ready for the case when there is no .gitignore, that could be possible.

-- | Forever listens for any file changes at the very top level of
-- @waspProjectDir@, and also for any changes at any depth in the
-- @waspProjectDir@/src/ dir. If there is a change,
-- compiles Wasp source files in @waspProjectDir@ and regenerates files in
-- @outDir@. It will defer recompilation until no new change was detected for
-- a short while (see 'quietPeriodBeforeRecompileInMicroseconds').
-- It reports watch startup, file changes, triggered recompiles, and finished
-- recompiles to @onWatcherEvent@.
watch ::
  Console ->
  Path' Abs (Dir WaspProjectDir) ->
  Path' Abs (Dir Wasp.Generator.GeneratedAppDir) ->
  (WatcherEvent -> IO ()) ->
  IO ()
watch console waspProjectDir outDir onWatcherEvent = do
  -- fsnotify reports paths under the canonical path of the watched dirs, which
  -- differs from the project dir's path if that goes through a symlink.
  canonicalWaspProjectDir <- canonicalizePath $ SP.fromAbsDir waspProjectDir
  FSN.withManager $ \mgr -> do
    chan <- newChan
    _ <- watchFilesAtTopLevelOfWaspProjectDir mgr chan
    _ <- watchFilesAtAllLevelsOfDirInWaspProjectDir mgr chan srcDirInWaspProjectDir
    onWatcherEvent WatchStarted
    listenForEvents canonicalWaspProjectDir chan =<< getCurrentTime
  where
    watchFilesAtTopLevelOfWaspProjectDir mgr chan =
      FSN.watchDir mgr (SP.fromAbsDir waspProjectDir) eventFilter (onEvent chan)
      where
        eventFilter event =
          isWatchedFile filename && filename /= "package-lock.json"
          where
            filename = FP.takeFileName $ FSN.eventPath event

    watchFilesAtAllLevelsOfDirInWaspProjectDir mgr chan dirInWaspProjectDir =
      FSN.watchTree mgr (SP.fromAbsDir $ waspProjectDir </> dirInWaspProjectDir) eventFilter (onEvent chan)
      where
        eventFilter = isWatchedFile . FP.takeFileName . FSN.eventPath

    onEvent :: Chan FSN.Event -> FSN.Event -> IO ()
    onEvent chan event = do
      onWatcherEvent $ FileChanged $ FSN.eventTime event
      writeChan chan event

    -- TODO: Might be valuable to also filter out files from .gitignore.
    isWatchedFile :: String -> Bool
    isWatchedFile filename =
      not (isEditorTmpFile filename)
        && filename /= ".DS_Store"

    listenForEvents :: FilePath -> Chan FSN.Event -> UTCTime -> IO ()
    listenForEvents canonicalWaspProjectDir chan lastCompileTime = do
      event <- readChan chan
      if isStaleEvent event lastCompileTime
        then -- Ignore delayed/stale events older than our last compile time.
          listenForEvents canonicalWaspProjectDir chan lastCompileTime
        else do
          -- Even though we wait for a quiet period before triggering the
          -- recompile, the app is already out of date, so we notify right away.
          onWatcherEvent RecompileTriggered
          events <- collectEventsUntilQuiet chan lastCompileTime event
          currentTime <- getCurrentTime
          recompile currentTime $ mapMaybe (eventToProjectFile canonicalWaspProjectDir) events
          listenForEvents canonicalWaspProjectDir chan currentTime

    -- Collects events until no new events are received for
    -- 'quietPeriodBeforeRecompileInMicroseconds'. If a stale event arrives during an active
    -- timer window, we immediately return control to the caller.
    collectEventsUntilQuiet :: Chan FSN.Event -> UTCTime -> FSN.Event -> IO [FSN.Event]
    collectEventsUntilQuiet chan lastCompileTime firstEvent =
      collectEvents [firstEvent]
      where
        collectEvents events = do
          eventOrDelay <- race (readChan chan) (threadDelay quietPeriodBeforeRecompileInMicroseconds)
          case eventOrDelay of
            Left event
              | isStaleEvent event lastCompileTime -> return events
              | otherwise ->
                  -- We have a new event, restart waiting process.
                  collectEvents $ event : events
            Right () -> return events

    eventToProjectFile :: FilePath -> FSN.Event -> Maybe (Path' (Rel WaspProjectDir) File')
    eventToProjectFile canonicalWaspProjectDir event =
      SP.parseRelFile $ FP.normalise $ FP.makeRelative canonicalWaspProjectDir (FSN.eventPath event)

    isStaleEvent :: FSN.Event -> UTCTime -> Bool
    isStaleEvent event lastCompileTime = FSN.eventTime event < lastCompileTime

    recompilationFailedText = "Recompilation failed"

    recompile :: UTCTime -> [Path' (Rel WaspProjectDir) File'] -> IO ()
    recompile compileStartTime changedProjectFiles =
      -- TODO: Review before merging. The task runs around the compile and the
      -- `Recompiled` event, so whoever handles the event (see `Dev.hs`) reports
      -- from inside the task.
      void $
        runTaskWithStatusReport
          console.reporter
          "Recompiling on file change..."
          (describeCompileEnd "Recompilation on file change succeeded." recompilationFailedText)
          recompilationFailedText
          (compileAndNotify compileStartTime changedProjectFiles)

    compileAndNotify :: UTCTime -> [Path' (Rel WaspProjectDir) File'] -> IO CompileResult
    compileAndNotify compileStartTime changedProjectFiles = do
      compileResult <- compileAndCheckDb
      onWatcherEvent $ Recompiled compileStartTime changedProjectFiles compileResult
      return compileResult

    -- TODO: Review before merging. The check for database migrations is here,
    -- and not with the rest of the post-compile work in `Dev.hs`, because the
    -- task's end line counts the warning it gives.
    compileAndCheckDb :: IO CompileResult
    compileAndCheckDb = do
      compileResult <- compileIO console waspProjectDir outDir
      dbWarnings <- case _compileOutcome compileResult of
        Right appSpec -> warnIfDbNeedsMigration console.writeRawOutput appSpec outDir
        Left _ -> return []
      return compileResult {_compileWarnings = _compileWarnings compileResult ++ dbWarnings}

    -- TODO: This is a hardcoded approach to ignoring most of the common tmp files that editors
    --   create next to the source code. Bad thing here is that users can't modify this,
    --   so better approach would be probably to use information from .gitignore instead, or
    --   maybe combining the two somehow.
    isEditorTmpFile :: String -> Bool
    isEditorTmpFile filename =
      or
        [ ".#" `isPrefixOf` filename, -- Emacs lock files.
          "#" `isPrefixOf` filename && "#" `isSuffixOf` filename, -- Emacs auto-save files.
          "~" `isSuffixOf` filename, -- Emacs and vim backup files.
          "." `isPrefixOf` filename && ".swp" `isSuffixOf` filename, -- Vim swp files.
          "." `isPrefixOf` filename && ".un~" `isSuffixOf` filename -- Vim undo files.
        ]

-- | How long the watcher waits without new file changes before it recompiles.
-- Editors write a saved file in a few milliseconds (also when they write a temp
-- file and rename it), and tools like `git checkout` write their files in one
-- continuous burst, so this is long enough to catch those in one recompile.
-- Changes that arrive later, or during a recompile, trigger one more recompile
-- right after it.
quietPeriodBeforeRecompileInMicroseconds :: Int
quietPeriodBeforeRecompileInMicroseconds = 200 * microsecondsInAMillisecond
  where
    microsecondsInAMillisecond = 1000
