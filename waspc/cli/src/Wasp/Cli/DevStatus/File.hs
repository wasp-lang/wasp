module Wasp.Cli.DevStatus.File
  ( DevStatusFile,
    devStatusFileInWaspProjectDir,
    writeDevStatusFile,
    readDevStatusFile,
    removeDevStatusFile,
  )
where

import Control.Exception (IOException, try)
import qualified Data.Aeson as Aeson
import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as BL
import StrongPath (Abs, Dir, File, Path', Rel, relfile, (</>))
import qualified StrongPath as SP
import qualified System.Directory as Directory
import Wasp.Cli.DevStatus.Data (DevStatus)
import Wasp.Project.Common (WaspProjectDir, dotWaspDirInWaspProjectDir)
import qualified Wasp.Util.IO as IOUtil

-- | Mirrors the 'DevStatus' of the running `wasp start` session, for other
-- processes to read. It only exists while `wasp start` runs.
data DevStatusFile

devStatusFileInWaspProjectDir :: Path' (Rel WaspProjectDir) (File DevStatusFile)
devStatusFileInWaspProjectDir = dotWaspDirInWaspProjectDir </> [relfile|dev-status.json|]

-- | We write to a temporary file and rename it into place, so readers never
-- see a half-written file.
writeDevStatusFile :: Path' Abs (Dir WaspProjectDir) -> DevStatus -> IO ()
writeDevStatusFile waspProjectDir devStatus = do
  BL.writeFile (SP.fromAbsFile tmpFilePath) $ Aeson.encode devStatus
  Directory.renameFile (SP.fromAbsFile tmpFilePath) (SP.fromAbsFile filePath)
  where
    tmpFilePath = waspProjectDir </> dotWaspDirInWaspProjectDir </> [relfile|dev-status.json.tmp|]
    filePath = waspProjectDir </> devStatusFileInWaspProjectDir

-- | Returns 'Nothing' if the file is missing or we can't parse it.
readDevStatusFile :: Path' Abs (Dir WaspProjectDir) -> IO (Maybe DevStatus)
readDevStatusFile waspProjectDir =
  try (B.readFile $ SP.fromAbsFile filePath) >>= \case
    Left (_ :: IOException) -> return Nothing
    Right contents -> return $ Aeson.decodeStrict contents
  where
    filePath = waspProjectDir </> devStatusFileInWaspProjectDir

removeDevStatusFile :: Path' Abs (Dir WaspProjectDir) -> IO ()
removeDevStatusFile waspProjectDir =
  IOUtil.deleteFileIfExists $ waspProjectDir </> devStatusFileInWaspProjectDir
