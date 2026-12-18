module Wasp.Cli.Shell.CapabilitiesTest where

import Test.Hspec
import Wasp.Cli.Shell.Capabilities (Surroundings (..), doesOutputShowStyles, isOutputWatched)

spec_isOutputWatched :: Spec
spec_isOutputWatched = do
  it "is watched in a normal terminal" $ do
    isOutputWatched normalTerminal `shouldBe` True

  it "is not watched when the output goes to a file (`wasp start > log.txt`)" $ do
    isOutputWatched normalTerminal {isOutputTerminal = False} `shouldBe` False

  it "is not watched on CI, even in a terminal" $ do
    isOutputWatched normalTerminal {isOnCi = True} `shouldBe` False

  it "is watched in a dumb terminal and when NO_COLOR is set" $ do
    isOutputWatched normalTerminal {terminalType = Just "dumb"} `shouldBe` True
    isOutputWatched normalTerminal {noColor = Just "1"} `shouldBe` True

spec_doesOutputShowStyles :: Spec
spec_doesOutputShowStyles = do
  it "shows styles in a normal terminal" $ do
    doesOutputShowStyles normalTerminal `shouldBe` True

  it "doesn't show styles when the output goes to a file (`wasp start > log.txt`)" $ do
    doesOutputShowStyles normalTerminal {isOutputTerminal = False} `shouldBe` False

  it "shows styles on CI, when the output is a terminal" $ do
    doesOutputShowStyles normalTerminal {isOnCi = True} `shouldBe` True

  it "doesn't show styles in a dumb terminal" $ do
    doesOutputShowStyles normalTerminal {terminalType = Just "dumb"} `shouldBe` False

  it "doesn't show styles when NO_COLOR is set" $ do
    doesOutputShowStyles normalTerminal {noColor = Just "1"} `shouldBe` False

  it "ignores an empty NO_COLOR" $ do
    doesOutputShowStyles normalTerminal {noColor = Just ""} `shouldBe` True

normalTerminal :: Surroundings
normalTerminal =
  Surroundings
    { isOutputTerminal = True,
      isOnCi = False,
      terminalType = Just "xterm-256color",
      noColor = Nothing
    }
