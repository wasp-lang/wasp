module Wasp.Cli.DevStatus.File
  ( writeDevStatusFile,
    readDevStatusFile,
    readDevStatusOfLockHolder,
    removeDevStatusFile,
  )
where

import Control.Exception (IOException, try)
import Control.Monad (mfilter)
import qualified Data.Aeson as Aeson
import qualified Data.ByteString as B
import StrongPath (Abs, Dir, File, Path', Rel, relfile, (</>))
import qualified StrongPath as SP
import Wasp.Cli.DevStatus.Data (DevStatus (..))
import Wasp.Cli.ProjectLock.Data (ProjectLockData (..))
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
  try (B.readFile $ SP.fromAbsFile $ waspProjectDir </> devStatusFileInWaspProjectDir) >>= \case
    Left (_ :: IOException) -> return Nothing
    Right contents -> return $ Aeson.decodeStrict contents

-- | The dev status of the process that holds the project lock, if it wrote
-- one.
readDevStatusOfLockHolder :: Path' Abs (Dir WaspProjectDir) -> ProjectLockData -> IO (Maybe DevStatus)
readDevStatusOfLockHolder waspProjectDir lockHolder =
  mfilter isWrittenByLockHolder <$> readDevStatusFile waspProjectDir
  where
    -- A crashed `wasp start` leaves its file behind, and the lock holder can
    -- then be some other Wasp command.
    isWrittenByLockHolder devStatus = devStatus.pid == lockHolder.pid

removeDevStatusFile :: Path' Abs (Dir WaspProjectDir) -> IO ()
removeDevStatusFile waspProjectDir =
  IOUtil.deleteFileIfExists $ waspProjectDir </> devStatusFileInWaspProjectDir
