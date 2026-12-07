module Wasp.Cli.DevStatus.File
  ( DevStatusFile,
    devStatusFileInWaspProjectDir,
    DevStatusLockFile,
    devStatusLockFileInWaspProjectDir,
    writeDevStatusFile,
    readDevStatusFile,
    removeDevStatusFile,
  )
where

import Control.Exception (IOException, try)
import qualified Data.Aeson as Aeson
import qualified Data.ByteString as B
import StrongPath (Abs, Dir, File, Path', Rel, relfile, (</>))
import qualified StrongPath as SP
import qualified System.Directory as Directory
import Wasp.Cli.DevStatus.Data (DevStatus)
import Wasp.Project.Common (WaspProjectDir, dotWaspDirInWaspProjectDir)
import qualified Wasp.Util.IO as IOUtil

-- | Mirrors the 'DevStatus' of the running `wasp dev` session, for other
-- processes to read. It only exists while `wasp dev` runs (unless it crashed).
data DevStatusFile

devStatusFileInWaspProjectDir :: Path' (Rel WaspProjectDir) (File DevStatusFile)
devStatusFileInWaspProjectDir = dotWaspDirInWaspProjectDir </> [relfile|dev-status.json|]

-- | Empty lock file held exclusively while `wasp dev` runs, so readers can
-- tell a live dev status file from one left behind by a crash.
data DevStatusLockFile

devStatusLockFileInWaspProjectDir :: Path' (Rel WaspProjectDir) (File DevStatusLockFile)
devStatusLockFileInWaspProjectDir = dotWaspDirInWaspProjectDir </> [relfile|.dev-status.lock|]

writeDevStatusFile :: Path' Abs (Dir WaspProjectDir) -> DevStatus -> IO ()
writeDevStatusFile waspProjectDir devStatus = do
  Directory.createDirectoryIfMissing True $ SP.fromAbsDir $ SP.parent filePath
  IOUtil.writeFileBytesAtomically filePath $ Aeson.encode devStatus
  where
    filePath = waspProjectDir </> devStatusFileInWaspProjectDir

readDevStatusFile :: Path' Abs (Dir WaspProjectDir) -> IO (Maybe DevStatus)
readDevStatusFile waspProjectDir =
  try (B.readFile $ SP.fromAbsFile $ waspProjectDir </> devStatusFileInWaspProjectDir) >>= \case
    Left (_ :: IOException) -> return Nothing
    Right contents -> return $ Aeson.decodeStrict contents

removeDevStatusFile :: Path' Abs (Dir WaspProjectDir) -> IO ()
removeDevStatusFile waspProjectDir =
  IOUtil.deleteFileIfExists $ waspProjectDir </> devStatusFileInWaspProjectDir
