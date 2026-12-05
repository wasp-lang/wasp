module Wasp.Cli.DevStatus.FileTest where

import Test.Hspec
import Wasp.Cli.DevStatus.Data (makeInitialDevStatus)
import Wasp.Cli.DevStatus.File (readDevStatusOfLockHolder, writeDevStatusFile)
import Wasp.Cli.DevStatus.HandleTest (withWaspProjectDir)
import Wasp.Cli.ProjectLock.Data (ProjectLockData (..))

spec_readDevStatusOfLockHolder :: Spec
spec_readDevStatusOfLockHolder = do
  it "reads the dev status that the lock holder wrote" $
    readDevStatusWrittenBy 42 ProjectLockData {pid = 42} `shouldReturn` Just (makeInitialDevStatus 42)

  it "ignores a dev status that another process left behind" $
    readDevStatusWrittenBy 42 ProjectLockData {pid = 43} `shouldReturn` Nothing
  where
    readDevStatusWrittenBy writerPid lockHolder =
      withWaspProjectDir $ \waspProjectDir -> do
        writeDevStatusFile waspProjectDir $ makeInitialDevStatus writerPid
        readDevStatusOfLockHolder waspProjectDir lockHolder
