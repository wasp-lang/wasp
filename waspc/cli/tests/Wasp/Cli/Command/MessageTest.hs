module Wasp.Cli.Command.MessageTest where

import Test.Hspec
import Wasp.Cli.Command (addWarnings)
import Wasp.Cli.Command.Message (runTaskC)
import Wasp.Cli.CommandTest (messagesOf, sendInfo, warning)

spec_runTaskC :: Spec
spec_runTaskC = do
  describe "runTaskC" $ do
    it "reports the warnings of a task after the line that says it succeeded" $ do
      let command = do
            runTaskC "Compiling" $ addWarnings [warning "first"]
            sendInfo "after the task"
      messagesOf command `shouldReturn` ["started: Compiling", "succeeded: Compiling", "warning: first", "info: after the task"]

    it "reports the warnings of a nested task under that task" $ do
      let command =
            runTaskC "Outer" $ do
              addWarnings [warning "of the outer task"]
              runTaskC "Inner" $ addWarnings [warning "of the inner task"]
      messagesOf command
        `shouldReturn` [ "started: Outer",
                         "started: Inner",
                         "succeeded: Inner",
                         "warning: of the inner task",
                         "succeeded: Outer",
                         "warning: of the outer task"
                       ]
