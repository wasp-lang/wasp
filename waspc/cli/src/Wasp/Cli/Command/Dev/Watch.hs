module Wasp.Cli.Command.Dev.Watch
  ( watch,
    WatcherEvent (..),
  )
where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (race)
import Control.Concurrent.Chan (Chan, newChan, readChan, writeChan)
import Data.List (isPrefixOf, isSuffixOf)
import Data.Maybe (mapMaybe)
import Data.Time.Clock (UTCTime, getCurrentTime)
import StrongPath (Abs, Dir, File', Path', Rel, (</>))
import StrongPath qualified as SP
import System.Directory (canonicalizePath)
import System.FSNotify qualified as FSN
import System.FilePath qualified as FP
import Wasp.Project (WaspProjectDir)
import Wasp.Project.Common (srcDirInWaspProjectDir)

data WatcherEvent
  = WatchStarted
  | -- | Comes for every file change, also for the ones the watcher ignores.
    FileChanged UTCTime
  | -- | Comes once per batch of changes, as soon as the first of them arrives.
    ProjectOutOfDate
  | -- | Comes once no new change has arrived for a short while, with the time
    -- the changes settled and the changed files. The watcher waits for the
    -- handler to return before it starts the next batch, and leaves changes
    -- older than that time out of it. 'FileChanged' keeps coming in the
    -- meantime.
    ChangesSettled UTCTime [Path' (Rel WaspProjectDir) File']

-- TODO: Idea: Read .gitignore file, and ignore everything from it. This will then also cover the
--   .wasp dir, and users can easily add any custom stuff they want ignored. But, we also have to
--   be ready for the case when there is no .gitignore, that could be possible.

-- | Forever listens for any file changes at the very top level of
-- @waspProjectDir@, and also for any changes at any depth in the
-- @waspProjectDir@/src/ dir. If there is a change,
-- it says so once no new change was detected for a short while (see
-- 'quietPeriodBeforeChangesSettleInMicroseconds').
-- It reports watch startup, file changes, the project going out of date, and
-- settled changes to @reportEvent@.
watch ::
  Path' Abs (Dir WaspProjectDir) ->
  (WatcherEvent -> IO ()) ->
  IO ()
watch waspProjectDir reportEvent = do
  -- fsnotify reports paths under the canonical path of the watched dirs, which
  -- differs from the project dir's path if that goes through a symlink.
  canonicalWaspProjectDir <- canonicalizePath $ SP.fromAbsDir waspProjectDir
  FSN.withManager $ \mgr -> do
    chan <- newChan
    _ <- watchFilesAtTopLevelOfWaspProjectDir mgr chan
    _ <- watchFilesAtAllLevelsOfDirInWaspProjectDir mgr chan srcDirInWaspProjectDir
    reportEvent WatchStarted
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
      reportEvent $ FileChanged $ FSN.eventTime event
      writeChan chan event

    -- TODO: Might be valuable to also filter out files from .gitignore.
    isWatchedFile :: String -> Bool
    isWatchedFile filename =
      not (isEditorTmpFile filename)
        && filename /= ".DS_Store"

    listenForEvents :: FilePath -> Chan FSN.Event -> UTCTime -> IO ()
    listenForEvents canonicalWaspProjectDir chan lastSettleTime = do
      event <- readChan chan
      if isStaleEvent event lastSettleTime
        then -- Ignore delayed/stale events older than the last time the changes settled.
          listenForEvents canonicalWaspProjectDir chan lastSettleTime
        else do
          -- Even though we wait for a quiet period before saying that the changes
          -- settled, the app is already out of date, so we notify right away.
          reportEvent ProjectOutOfDate
          events <- collectEventsUntilQuiet chan lastSettleTime event
          currentTime <- getCurrentTime
          reportEvent $ ChangesSettled currentTime $ mapMaybe (eventToProjectFile canonicalWaspProjectDir) events
          listenForEvents canonicalWaspProjectDir chan currentTime

    -- Collects events until no new events are received for
    -- 'quietPeriodBeforeChangesSettleInMicroseconds'. If a stale event arrives during an active
    -- timer window, we immediately return control to the caller.
    collectEventsUntilQuiet :: Chan FSN.Event -> UTCTime -> FSN.Event -> IO [FSN.Event]
    collectEventsUntilQuiet chan lastSettleTime firstEvent =
      collectEvents [firstEvent]
      where
        collectEvents events = do
          eventOrDelay <- race (readChan chan) (threadDelay quietPeriodBeforeChangesSettleInMicroseconds)
          case eventOrDelay of
            Left event
              | isStaleEvent event lastSettleTime -> return events
              | otherwise ->
                  -- We have a new event, restart waiting process.
                  collectEvents $ event : events
            Right () -> return events

    eventToProjectFile :: FilePath -> FSN.Event -> Maybe (Path' (Rel WaspProjectDir) File')
    eventToProjectFile canonicalWaspProjectDir event =
      SP.parseRelFile $ FP.normalise $ FP.makeRelative canonicalWaspProjectDir (FSN.eventPath event)

    isStaleEvent :: FSN.Event -> UTCTime -> Bool
    isStaleEvent event lastSettleTime = FSN.eventTime event < lastSettleTime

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

-- | How long the watcher waits without new file changes before it says that
-- the changes settled.
-- Editors write a saved file in a few milliseconds (also when they write a temp
-- file and rename it), and tools like `git checkout` write their files in one
-- continuous burst, so this is long enough to catch those in one batch.
-- Changes that arrive later, or while the handler of the settled changes runs,
-- make one more batch right after it.
quietPeriodBeforeChangesSettleInMicroseconds :: Int
quietPeriodBeforeChangesSettleInMicroseconds = 200 * microsecondsInAMillisecond
  where
    microsecondsInAMillisecond = 1000
