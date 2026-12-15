module Generator.FileDraft.CopyFileDraftTest where

import Fixtures.Paths (systemSPRoot)
import Generator.MockWritableMonad qualified as Mock
import StrongPath qualified as SP
import Test.Hspec
import Wasp.Generator.FileDraft

spec_CopyFileDraft :: Spec
spec_CopyFileDraft = do
  describe "write" $ do
    it "Creates new file by copying existing file" $ do
      let mock = write dstDir fileDraft
      let mockLogs = Mock.getMockLogs mock Mock.defaultMockConfig
      mockLogs.createDirectoryIfMissing_calls
        `shouldBe` [(True, SP.toFilePath $ SP.parent expectedDstPath)]
      mockLogs.copyFile_calls
        `shouldBe` [(SP.toFilePath expectedSrcPath, SP.toFilePath expectedDstPath)]
  where
    (dstDir, dstPath, srcPath) =
      ( systemSPRoot SP.</> [SP.reldir|a/b|],
        [SP.relfile|c/d/dst.txt|],
        systemSPRoot SP.</> [SP.relfile|e/src.txt|]
      )
    fileDraft = createCopyFileDraft dstPath srcPath
    expectedSrcPath = srcPath
    expectedDstPath = dstDir SP.</> dstPath
