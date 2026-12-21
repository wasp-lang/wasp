module Wasp.Cli.Command.Common
  ( throwIfExeIsNotAvailable,
    deleteDirectoryIfExistsVerbosely,
  )
where

import Control.Monad.Except qualified as E
import Control.Monad.IO.Class (liftIO)
import StrongPath (Abs, Dir, Path')
import StrongPath qualified as SP
import StrongPath.Operations
import System.Directory (findExecutable)
import Wasp.Cli.Command (Command, singleProblemError)
import Wasp.Cli.Command.Message (cliSendMessageC, runTaskC)
import Wasp.Message qualified as Msg
import Wasp.Util.IO qualified as IOUtil

throwIfExeIsNotAvailable :: String -> String -> Command ()
throwIfExeIsNotAvailable exeName explanationMsg = do
  liftIO (findExecutable exeName) >>= \case
    Just _ -> return ()
    Nothing ->
      E.throwError $
        singleProblemError ("Couldn't find `" <> exeName <> "` executable") explanationMsg

deleteDirectoryIfExistsVerbosely :: Path' Abs (Dir d) -> Command ()
deleteDirectoryIfExistsVerbosely dir = do
  dirExist <- liftIO $ IOUtil.doesDirectoryExist dir
  if dirExist
    then runTaskC ("Deleting the " ++ dirName ++ " directory") $ liftIO $ IOUtil.removeDirectory dir
    else cliSendMessageC $ Msg.Info $ "Nothing to delete: The " ++ dirName ++ " directory does not exist."
  where
    dirName = SP.toFilePath $ basename dir
