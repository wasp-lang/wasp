module Wasp.Cli.Command.Watch
  ( watch,
  )
where

import Control.Concurrent (MVar, threadDelay)
import Control.Concurrent.Async (race)
import Control.Concurrent.Chan (Chan, newChan, readChan, writeChan)
import Control.Concurrent.MVar (tryPutMVar, tryTakeMVar)
import Control.Monad.Except (runExceptT, throwError)
import Control.Monad.IO.Class (liftIO)
import Data.List (isPrefixOf, isSuffixOf)
import Data.Maybe (mapMaybe)
import Data.Time.Clock (UTCTime, getCurrentTime)
import StrongPath (Abs, Dir, File', Path', Rel, (</>))
import qualified StrongPath as SP
import System.Directory (canonicalizePath)
import qualified System.FSNotify as FSN
import qualified System.FilePath as FP
import Wasp.AppSpec (AppSpec)
import Wasp.Cli.Command (CommandError (..), compileCommandError, reportCommandError)
import Wasp.Cli.Command.Compile (CompileResult (..), compileIO, reportSuccessfulCompile)
import Wasp.Cli.Console (Console (..))
import Wasp.Cli.Console.Reporter (Reporter (..))
import Wasp.Cli.ProjectLock.Data (WatcherStatus (..))
import Wasp.Cli.ProjectLock.Handle (ProjectLock, setWatcherStatus)
import qualified Wasp.Generator.Common as Wasp.Generator
import Wasp.Generator.ServerGenerator.Start (CompileChanges (..), CompileOutcome (..), ServerEvent (..))
import Wasp.Project (CompileError, CompileWarning, WaspProjectDir, compileResultWarningsAndErrors, warnIfDbNeedsMigration)
import Wasp.Project.Common (srcDirInWaspProjectDir)
import Wasp.Project.RunConfig (ProjectRunConfig)

-- TODO: Idea: Read .gitignore file, and ignore everything from it. This will then also cover the
--   .wasp dir, and users can easily add any custom stuff they want ignored. But, we also have to
--   be ready for the case when there is no .gitignore, that could be possible.

-- | Forever listens for any file changes at the very top level of
-- @waspProjectDir@, and also for any changes at any depth in the
-- @waspProjectDir@/src/ dir. If there is a change,
-- compiles Wasp source files in @waspProjectDir@ and regenerates files in
-- @outDir@. It will defer recompilation until no new change was detected for
-- a short while (see 'quietPeriodBeforeRecompileInMicroseconds'). It also
-- takes 'ongoingCompilationResultMVar' MVar, into which it stores the result
-- (warnings, errors) of the latest (re)compile whenever it happens. If there is already something in the MVar, it will get overwritten.
-- It reports file changes as they happen, and compiles once they finish, to
-- 'onServerEvent'. Each successful compile comes with the run config that
-- @makeProjectRunConfig@ makes for the compiled 'AppSpec'.
--
-- It assumes the project was successfully compiled just before calling it, so
-- it starts as 'UpToDate', and from then on it uses the given @projectLock@ to
-- keep other Wasp processes posted about the state of the generated app.
watch ::
  Console ->
  Path' Abs (Dir WaspProjectDir) ->
  Path' Abs (Dir Wasp.Generator.GeneratedAppDir) ->
  ProjectLock ->
  MVar ([CompileWarning], [CompileError]) ->
  (AppSpec -> IO ProjectRunConfig) ->
  (ServerEvent -> IO ()) ->
  IO ()
watch console waspProjectDir outDir projectLock ongoingCompilationResultMVar makeProjectRunConfig onServerEvent = do
  -- fsnotify reports paths under the canonical path of the watched dirs, which
  -- differs from the project dir's path if that goes through a symlink.
  canonicalWaspProjectDir <- canonicalizePath $ SP.fromAbsDir waspProjectDir
  FSN.withManager $ \mgr -> do
    chan <- newChan
    _ <- watchFilesAtTopLevelOfWaspProjectDir mgr chan
    _ <- watchFilesAtAllLevelsOfDirInWaspProjectDir mgr chan srcDirInWaspProjectDir
    setWatcherStatus projectLock UpToDate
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
      onServerEvent $ FilesChanged $ FSN.eventTime event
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
          -- recompile, the app is already out of date, so we set the status to
          -- Compiling immediately.
          setWatcherStatus projectLock Compiling
          events <- collectEventsUntilQuiet chan lastCompileTime event
          currentTime <- getCurrentTime
          recompile currentTime $ mapMaybe (eventToProjectFile canonicalWaspProjectDir) events
          listenForEvents canonicalWaspProjectDir chan currentTime

    updateOngoingCompilationResultMVar :: ([CompileWarning], [CompileError]) -> IO ()
    updateOngoingCompilationResultMVar (warnings, errors) =
      -- Here we first ensure that MVar is empty, by taking from it if there is anything in it,
      -- and then we put into it the new compilation result.
      -- This is not atomic so in theory somebody could interject and put their own value
      -- just before we put the new value, but there is nobody else putting stuff into it
      -- at this moment so it will always be ok. We still use `tryPut` to avoid blocking in such
      -- case, even if only theoretical.
      tryTakeMVar ongoingCompilationResultMVar
        >> tryPutMVar ongoingCompilationResultMVar (warnings, errors)
        >> return ()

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

    recompile :: UTCTime -> [Path' (Rel WaspProjectDir) File'] -> IO ()
    recompile compileStartTime changedProjectFiles = do
      recompileResult <-
        runExceptT $
          runTaskWithStatusReport console.reporter "Recompiling on file change..." "Recompilation on file change succeeded." $
            do
              compileResult <- liftIO $ compileIO console waspProjectDir outDir
              let (compileWarnings, errors) = compileResultWarningsAndErrors compileResult
              dbWarnings <- case _compileOutcome compileResult of
                Right appSpec -> liftIO $ warnIfDbNeedsMigration console.writeRawOutput appSpec outDir
                Left _ -> return []
              let warnings = compileWarnings ++ dbWarnings
              case _compileOutcome compileResult of
                Right appSpec -> do
                  liftIO $ reportSuccessfulCompile console.reporter warnings
                  return (compileResult, appSpec, warnings)
                Left _ ->
                  throwError
                    $ compileCommandError "Recompilation on file change failed." errors warnings
                    $ show (length errors) ++ " errors found"

      (compileOutcome, warnings, errors) <- case recompileResult of
        Right (compileResult, appSpec, successWarnings) -> do
          projectRunConfig <- makeProjectRunConfig appSpec
          let compileChanges =
                CompileChanges
                  { _compileStartTime = compileStartTime,
                    _changedProjectFiles = changedProjectFiles,
                    _changedGeneratedAppPaths = _compileChangedGeneratedAppPaths compileResult
                  }
          return (SuccessfulCompile projectRunConfig compileChanges, successWarnings, [])
        Left recompileError -> do
          -- The command carries on, so the error is reported here and not thrown.
          reportCommandError console.reporter recompileError
          return (FailedCompile, _warnings recompileError, _errors recompileError)
      setWatcherStatus projectLock $ if null errors then UpToDate else CompilationFailed
      updateOngoingCompilationResultMVar (warnings, errors)
      onServerEvent $ Compiled compileOutcome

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
