module Wasp.Cli.Shell.CapabilitiesTest where

import Test.Hspec
import Wasp.Cli.Shell.Capabilities (Capabilities (..), Surroundings (..), decideCapabilities)

spec_decideCapabilities :: Spec
spec_decideCapabilities = do
  it "styles the output and prompts in a normal terminal" $ do
    decideCapabilities normalTerminal
      `shouldBe` everything

  it "doesn't style the output or prompt when the output goes to a file (`wasp start > log.txt`)" $ do
    decideCapabilities normalTerminal {isOutputTerminal = False}
      `shouldBe` everything {canStyleOutput = False, canPrompt = False}

  it "doesn't style only the error output when it goes to a file (`wasp start 2> errors.txt`)" $ do
    decideCapabilities normalTerminal {isErrorOutputTerminal = False}
      `shouldBe` everything {canStyleErrorOutput = False}

  it "styles the output but doesn't prompt when the input is piped in (`echo y | wasp uninstall`)" $ do
    decideCapabilities normalTerminal {isInputTerminal = False}
      `shouldBe` everything {canPrompt = False}

  it "prompts but doesn't style the output in a dumb terminal" $ do
    decideCapabilities normalTerminal {terminalType = Just "dumb"}
      `shouldBe` onlyPrompting

  it "prompts but doesn't style the output when NO_COLOR is set" $ do
    decideCapabilities normalTerminal {noColor = Just "1"}
      `shouldBe` onlyPrompting

  it "ignores an empty NO_COLOR" $ do
    decideCapabilities normalTerminal {noColor = Just ""}
      `shouldBe` everything

  it "doesn't style the output or prompt on CI, even in a terminal" $ do
    decideCapabilities normalTerminal {isOnCi = True}
      `shouldBe` Capabilities {canPrompt = False, canStyleOutput = False, canStyleErrorOutput = False}
  where
    normalTerminal =
      Surroundings
        { isInputTerminal = True,
          isOutputTerminal = True,
          isErrorOutputTerminal = True,
          isOnCi = False,
          terminalType = Just "xterm-256color",
          noColor = Nothing
        }

    everything = Capabilities {canPrompt = True, canStyleOutput = True, canStyleErrorOutput = True}
    onlyPrompting = Capabilities {canPrompt = True, canStyleOutput = False, canStyleErrorOutput = False}
