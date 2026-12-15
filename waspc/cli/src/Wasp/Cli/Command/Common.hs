module Wasp.Cli.Command.Common
  ( throwIfExeIsNotAvailable,
    deleteDirectoryIfExistsVerbosely,
  )
where

import Control.Monad (when)
import Control.Monad.Except qualified as E
import Control.Monad.IO.Class (liftIO)
import StrongPath (Abs, Dir, Path')
import StrongPath qualified as SP
import StrongPath.Operations
import System.Directory (findExecutable)
import Wasp.Cli.Command (Command, singleProblemError)
import Wasp.Cli.Command.Message (runTaskC)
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
  runTaskC ("Deleting the " ++ dirName ++ " directory...") (makeSuccessText dirExist) ("Failed to delete the " ++ dirName ++ " directory")
    $ when dirExist
    $ liftIO
    $ IOUtil.removeDirectory dir
  where
    makeSuccessText dirExist
      | dirExist = "Deleted the " ++ dirName ++ " directory."
      | otherwise = "Nothing to delete: The " ++ dirName ++ " directory does not exist."

    dirName = SP.toFilePath $ basename dir
