module Wasp.Cli.DevStatus.DataTest where

import qualified Data.Aeson as Aeson
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..), addUTCTime)
import System.Exit (ExitCode (..))
import Test.Hspec
import Wasp.Cli.DevStatus.Data
import Wasp.Cli.DevStatus.GeneratedAppStatus (GeneratedAppStatus (..))
import Wasp.Generator.DbGenerator.DbMigrationStatus (DbMigrationReason (..), DbMigrationStatus (..))
import Wasp.Generator.ServerGenerator.ServerStatus (ServerDownReason (..), ServerStatus (..))

spec_DevStatusData :: Spec
spec_DevStatusData = do
  describe "decodes what it encodes, for each server status" $
    mapM_
      ( \serverStatus -> it (show serverStatus) $ do
          let devStatus = recordServerStatus serverStatus $ makeInitialDevStatus 42
          Aeson.decode (Aeson.encode devStatus) `shouldBe` Just devStatus
      )
      [ ServerRunning compileTime,
        ServerUpdating,
        ServerDown ServerCompilationFailed,
        ServerDown ServerBundlingFailed,
        ServerDown $ ServerProcessExited ExitSuccess,
        ServerDown $ ServerProcessExited $ ExitFailure 1
      ]
  describe "recordGeneratedAppStatus" $ do
    it "updates generatedApp status" $ do
      let upToDate = recordGeneratedAppStatus UpToDate $ makeInitialDevStatus 42
      upToDate.generatedApp `shouldBe` UpToDate

      let compiling = recordGeneratedAppStatus Compiling upToDate
      compiling.generatedApp `shouldBe` Compiling

      let failed = recordGeneratedAppStatus CompilationFailed compiling
      failed.generatedApp `shouldBe` CompilationFailed

  describe "recordCompileSucceeded" $ do
    it "updates generatedApp, compile timestamp, and database atomically" $ do
      let updated = recordCompileSucceeded compileTime (DbNeedsMigration SchemaChanged) $ makeInitialDevStatus 42
      updated.generatedApp `shouldBe` UpToDate
      updated.lastSuccessfulCompileStartedAt `shouldBe` Just compileTime
      updated.database `shouldBe` Just (DbNeedsMigration SchemaChanged)

  describe "isServerUpToDate" $ do
    it "is true for a running server before the first recompile" $
      isServerUpToDate (devStatusWith UpToDate Nothing $ ServerRunning compileTime) `shouldBe` True
    it "is true for a running server built for the latest compile" $
      isServerUpToDate (devStatusWith UpToDate (Just compileTime) $ ServerRunning compileTime) `shouldBe` True
    it "is false for a running server built for an older compile" $
      isServerUpToDate (devStatusWith UpToDate (Just laterCompileTime) $ ServerRunning compileTime) `shouldBe` False
    it "is false while the generated app isn't up to date" $
      isServerUpToDate (devStatusWith Compiling Nothing $ ServerRunning compileTime) `shouldBe` False
    it "is false while the server is updating" $
      isServerUpToDate (devStatusWith UpToDate Nothing ServerUpdating) `shouldBe` False
  where
    compileTime = UTCTime (fromGregorian 2026 1 1) 0
    laterCompileTime = addUTCTime 1 compileTime
    devStatusWith generatedApp lastSuccessfulCompileStartedAt serverStatus =
      recordServerStatus serverStatus (makeInitialDevStatus 42) {generatedApp, lastSuccessfulCompileStartedAt}
