module Wasp.Cli.DevStatus.File
  ( writeDevStatusFile,
    readDevStatusFile,
    removeDevStatusFile,
  )
where

import Control.Exception (IOException, try)
import qualified Data.Aeson as Aeson
import qualified Data.ByteString as B
import StrongPath (Abs, Dir, File, Path', Rel, relfile, (</>))
import qualified StrongPath as SP
import Wasp.Cli.DevStatus.Data (DevStatus)
import Wasp.Project.Common (WaspProjectDir, dotWaspDirInWaspProjectDir)
import qualified Wasp.Util.IO as IOUtil

-- | Mirrors the 'DevStatus' of the running `wasp start` session, for other
-- processes to read. It only exists while `wasp start` runs.
data DevStatusFile

devStatusFileInWaspProjectDir :: Path' (Rel WaspProjectDir) (File DevStatusFile)
devStatusFileInWaspProjectDir = dotWaspDirInWaspProjectDir </> [relfile|dev-status.json|]

writeDevStatusFile :: Path' Abs (Dir WaspProjectDir) -> DevStatus -> IO ()
writeDevStatusFile waspProjectDir =
  IOUtil.writeFileBytesAtomically (waspProjectDir </> devStatusFileInWaspProjectDir) . Aeson.encode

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
