module Wasp.Cli.WatcherEventTest where

import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..))
import Test.Hspec
import Wasp.Cli.ProjectLock.Data (WatcherStatus (..))
import Wasp.Cli.WatcherEvent
import Wasp.Generator.ServerGenerator.Start (CompileChanges (..), CompileOutcome (..))
import Wasp.Project.RunConfig (ProjectRunConfig (..), makeLocalUrl)

spec_watcherStatusAfter :: Spec
spec_watcherStatusAfter = do
  it "is up to date once watching starts" $
    watcherStatusAfter WatchStarted `shouldBe` Just UpToDate
  it "is compiling once a change is detected" $
    watcherStatusAfter ChangeDetected `shouldBe` Just Compiling
  it "is up to date after a successful compile" $
    watcherStatusAfter (Compiled successfulCompile) `shouldBe` Just UpToDate
  it "is compilation failed after a failed compile" $
    watcherStatusAfter (Compiled $ FailedCompile time) `shouldBe` Just CompilationFailed
  it "doesn't change on a file change alone" $
    watcherStatusAfter (FileChanged time) `shouldBe` Nothing
  where
    time = UTCTime (fromGregorian 2026 1 1) 0
    successfulCompile =
      SuccessfulCompile
        ProjectRunConfig
          { clientUrl = makeLocalUrl 3000 Nothing,
            serverUrl = makeLocalUrl 3001 Nothing,
            clientPort = 3000,
            serverPort = 3001,
            databaseUrl = Nothing
          }
        CompileChanges
          { _compileStartTime = time,
            _changedProjectFiles = [],
            _changedGeneratedAppPaths = []
          }
