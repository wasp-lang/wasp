module Wasp.Cli.Console.Internal.TerminalReporterTest where

import Test.Hspec
import Wasp.Cli.Console.Internal.TerminalReporter (renderMessage)
import Wasp.Message qualified as Msg
import Wasp.Problem (ToolOutput (..))
import Wasp.Util.TextStyle (stripStyles, styleCode)

spec_renderMessage :: Spec
spec_renderMessage = do
  describe "with its styles removed" $ do
    it "shows an info as it is" $ do
      renderWithoutStyles (Msg.Info "Listening for file changes...")
        `shouldBe` "Listening for file changes..."

    it "marks a started task with a triangle" $ do
      renderWithoutStyles (Msg.Task $ Msg.TaskStarted "Compiling the project")
        `shouldBe` "▶ Compiling the project"

    it "marks a finished task as done" $ do
      renderWithoutStyles (Msg.Task $ Msg.TaskSucceeded "Compiling the project")
        `shouldBe` "✔ DONE Compiling the project"

    it "marks a failed task as failed" $ do
      renderWithoutStyles (Msg.Task $ Msg.TaskFailed "Building the SDK")
        `shouldBe` "✖ FAILED Building the SDK"

    it "labels an error and indents its details" $ do
      renderWithoutStyles (Msg.Failure "Cannot connect to the database" "It needs to be running.\nStart it first." Nothing)
        `shouldBe` "!  ERROR  Cannot connect to the database\n  It needs to be running.\n  Start it first."

    it "labels a warning" $ do
      renderWithoutStyles (Msg.Warning "You have unapplied migrations" "" Nothing)
        `shouldBe` "!  WARNING  You have unapplied migrations"

    it "shows what a failed tool printed behind a gutter, with its exit code" $ do
      let tscOutput = ToolOutput {command = "tsc", exitCode = 2, output = "src/a.ts(1,1): error TS1\n\nFound 1 error."}
      renderWithoutStyles (Msg.Failure "Your code has type errors." "" (Just tscOutput))
        `shouldBe` "!  ERROR  Your code has type errors.\n  Output of `tsc`:\n  │ src/a.ts(1,1): error TS1\n  │\n  │ Found 1 error.\n  └─ exited with code 2"

    it "keeps the backticks of code" $ do
      renderWithoutStyles (Msg.Info $ "Run " ++ styleCode "wasp install" ++ ".")
        `shouldBe` "Run `wasp install`."

  describe "with its styles" $ do
    it "shows code in yellow" $ do
      renderMessage (Msg.Info $ "Run " ++ styleCode "wasp install" ++ ".")
        `shouldBe` "Run \ESC[33m`wasp install`\ESC[39m."

    it "puts the label of an error on a red background and makes its headline bold" $ do
      renderMessage (Msg.Failure "Compilation failed" "" Nothing)
        `shouldBe` "\ESC[31m\ESC[1m!\ESC[0m \ESC[31m\ESC[7m\ESC[1m ERROR \ESC[0m \ESC[1mCompilation failed\ESC[0m"
  where
    renderWithoutStyles = stripStyles . renderMessage
