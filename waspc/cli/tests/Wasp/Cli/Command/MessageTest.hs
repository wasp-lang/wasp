module Wasp.Cli.Command.MessageTest where

import Control.Monad.Except (throwError)
import Test.Hspec
import Wasp.Cli.Command (CommandError (..), addWarnings)
import Wasp.Cli.Command.Message (runTaskC)
import Wasp.Cli.CommandTest (messagesOf, messagesOfFailing, sendInfo, warning)
import Wasp.Problem (Problem (..))

spec_runTaskC :: Spec
spec_runTaskC = do
  describe "runTaskC" $ do
    it "reports the warnings of a task after the line that says it succeeded and counts them" $ do
      let command = do
            runTaskC "Compiling" $ addWarnings [warning "first"]
            sendInfo "after the task"
      messagesOf command `shouldReturn` ["started: Compiling", "succeeded: Compiling: 1 warning", "warning: first", "info: after the task"]

    it "reports the warnings of a nested task under that task" $ do
      let command =
            runTaskC "Outer" $ do
              addWarnings [warning "of the outer task"]
              runTaskC "Inner" $ addWarnings [warning "of the inner task"]
      messagesOf command
        `shouldReturn` [ "started: Outer",
                         "started: Inner",
                         "succeeded: Inner: 1 warning",
                         "warning: of the inner task",
                         "succeeded: Outer: 1 warning",
                         "warning: of the outer task"
                       ]

    it "counts the errors and the warnings of a failed task on the line that says it failed" $ do
      let command =
            runTaskC "Compiling" $ do
              addWarnings [warning "first"]
              throwError $ CommandError {errors = [compileError "first", compileError "second"]}
      messagesOfFailing command
        `shouldReturn` [ "started: Compiling",
                         "failed: Compiling: 2 errors, 1 warning",
                         "error: first",
                         "error: second",
                         "warning: first"
                       ]
  where
    compileError errorHeadline = Problem {headline = errorHeadline, details = "", toolOutput = Nothing}
