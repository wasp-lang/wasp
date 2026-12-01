{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE RankNTypes #-}

module Generator.MockWritableMonad
  ( MockWritableMonad,
    MockWritableMonadLogs (..),
    MockWritableMonadConfig (..),
    getMockLogs,
    defaultMockConfig,
  )
where

import Control.Monad.State
import qualified Data.Aeson as Aeson
import Data.Bifunctor (first)
import Data.Text (Text, pack)
import Fixtures.Paths (systemSPRoot)
import StrongPath (Abs, Dir, Dir', File', Path', Rel, castDir, reldir, (</>))
import StrongPath.Operations (castFile)
import StrongPath.Types (File)
import Wasp.Generator.FileDraft.WritableMonad
import Wasp.Generator.Templates (TemplatesDir)
import qualified Wasp.Generator.WaspLibs.Common as WaspLibs

-- TODO: Instead of manually defining mock like this, consider using monad-mock package,
--   it should do most of this automatically, now there is a lot of boilerplate.
--   Or we ourselves can maybe use template haskell to reduce duplication.

defaultMockConfig :: MockWritableMonadConfig
defaultMockConfig =
  MockWritableMonadConfig
    { getTemplatesDirAbsPath_impl = systemSPRoot </> [reldir|mock/templates/dir|],
      getTemplateFileAbsPath_impl = \path -> systemSPRoot </> [reldir|mock/templates/dir|] </> path,
      compileAndRenderTemplate_impl = \_ _ -> pack "Mock template content",
      doesFileExist_impl = const True,
      doesDirectoryExist_impl = const True,
      readFileAsText_impl = \_ -> pack "Mock text file content",
      getLibsSourceDirAbsPath_impl = systemSPRoot </> [reldir|mock/libs/dir|]
    }

getMockLogs :: MockWritableMonad a -> MockWritableMonadConfig -> MockWritableMonadLogs
getMockLogs mock config = fst $ execState (unMockWritableMonad mock) (emptyLogs, config)
  where
    emptyLogs = MockWritableMonadLogs [] [] [] [] [] [] [] [] [] []

instance WritableMonad MockWritableMonad where
  writeFileFromText dstPath text = MockWritableMonad $ do
    modifyLogs (writeFileFromText_addCall dstPath text)

  readFileAsText srcPath = MockWritableMonad $ do
    modifyLogs (readFileAsText_addCall srcPath)
    (_, config) <- get
    return $ readFileAsText_impl config srcPath

  getTemplatesDirAbsPath = MockWritableMonad $ do
    modifyLogs getTemplatesDirAbsPath_addCall
    (_, config) <- get
    return $ getTemplatesDirAbsPath_impl config

  createDirectoryIfMissing createParents path = MockWritableMonad $ do
    modifyLogs (createDirectoryIfMissing_addCall createParents path)

  copyFile srcPath dstPath = MockWritableMonad $ do
    modifyLogs (copyFile_addCall srcPath dstPath)

  getTemplateFileAbsPath path = MockWritableMonad $ do
    modifyLogs (getTemplateFileAbsPath_addCall $ castFile path)
    (_, config) <- get
    return $ getTemplateFileAbsPath_impl config path

  compileAndRenderTemplate path json = MockWritableMonad $ do
    modifyLogs (compileAndRenderTemplate_addCall (castFile path) json)
    (_, config) <- get
    return $ compileAndRenderTemplate_impl config path json

  doesFileExist path = MockWritableMonad $ do
    (_, config) <- get
    return $ doesFileExist_impl config path

  doesDirectoryExist path = MockWritableMonad $ do
    (_, config) <- get
    return $ doesDirectoryExist_impl config path

  copyDirectoryRecursive srcPath dstPath = MockWritableMonad $ do
    modifyLogs (copyDirectoryRecursive_addCall (castDir srcPath) (castDir dstPath))

  removeDirectoryRecursive dir = MockWritableMonad $ do
    modifyLogs (removeDirectoryRecursive_addCall (castDir dir))

  getLibsSourceDirAbsPath = MockWritableMonad $ do
    modifyLogs getLibsSourceDirAbsPath_addCall
    (_, config) <- get
    return $ getLibsSourceDirAbsPath_impl config

  throwIO = throwIO

instance MonadIO MockWritableMonad where
  liftIO = undefined

modifyLogs :: (MonadState (a, b) m) => (a -> a) -> m ()
modifyLogs f = modify (first f)

newtype MockWritableMonad a = MockWritableMonad
  { unMockWritableMonad :: State (MockWritableMonadLogs, MockWritableMonadConfig) a
  }
  deriving (Monad, Applicative, Functor)

data MockWritableMonadLogs = MockWritableMonadLogs
  { writeFileFromText_calls :: [(FilePath, Text)],
    readFileAsText_calls :: [FilePath],
    getTemplatesDirAbsPath_calls :: [()],
    createDirectoryIfMissing_calls :: [(Bool, FilePath)],
    copyFile_calls :: [(FilePath, FilePath)],
    getTemplateFileAbsPath_calls :: [Path' (Rel TemplatesDir) File'],
    compileAndRenderTemplate_calls :: [(Path' (Rel TemplatesDir) File', Aeson.Value)],
    copyDirectoryRecursive_calls :: [(Path' Abs Dir', Path' Abs Dir')],
    removeDirectoryRecursive_calls :: [Path' Abs Dir'],
    getLibsSourceDirAbsPath_calls :: [()]
  }

data MockWritableMonadConfig = MockWritableMonadConfig
  { getTemplatesDirAbsPath_impl :: Path' Abs (Dir TemplatesDir),
    getTemplateFileAbsPath_impl :: forall a. Path' (Rel TemplatesDir) (File a) -> Path' Abs (File a),
    compileAndRenderTemplate_impl :: forall a. Path' (Rel TemplatesDir) (File a) -> Aeson.Value -> Text,
    doesFileExist_impl :: FilePath -> Bool,
    doesDirectoryExist_impl :: FilePath -> Bool,
    readFileAsText_impl :: FilePath -> Text,
    getLibsSourceDirAbsPath_impl :: Path' Abs (Dir WaspLibs.LibsSourceDir)
  }

writeFileFromText_addCall :: FilePath -> Text -> MockWritableMonadLogs -> MockWritableMonadLogs
writeFileFromText_addCall path text logs =
  logs {writeFileFromText_calls = (path, text) : writeFileFromText_calls logs}

readFileAsText_addCall :: FilePath -> MockWritableMonadLogs -> MockWritableMonadLogs
readFileAsText_addCall path logs =
  logs {readFileAsText_calls = path : readFileAsText_calls logs}

getTemplatesDirAbsPath_addCall :: MockWritableMonadLogs -> MockWritableMonadLogs
getTemplatesDirAbsPath_addCall logs =
  logs {getTemplatesDirAbsPath_calls = () : getTemplatesDirAbsPath_calls logs}

getTemplateFileAbsPath_addCall :: Path' (Rel TemplatesDir) File' -> MockWritableMonadLogs -> MockWritableMonadLogs
getTemplateFileAbsPath_addCall path logs =
  logs {getTemplateFileAbsPath_calls = path : getTemplateFileAbsPath_calls logs}

copyFile_addCall :: FilePath -> FilePath -> MockWritableMonadLogs -> MockWritableMonadLogs
copyFile_addCall srcPath dstPath logs =
  logs {copyFile_calls = (srcPath, dstPath) : copyFile_calls logs}

createDirectoryIfMissing_addCall :: Bool -> FilePath -> MockWritableMonadLogs -> MockWritableMonadLogs
createDirectoryIfMissing_addCall createParents path logs =
  logs
    { createDirectoryIfMissing_calls =
        (createParents, path) : createDirectoryIfMissing_calls logs
    }

copyDirectoryRecursive_addCall :: Path' Abs Dir' -> Path' Abs Dir' -> MockWritableMonadLogs -> MockWritableMonadLogs
copyDirectoryRecursive_addCall srcPath dstPath logs =
  logs {copyDirectoryRecursive_calls = (srcPath, dstPath) : copyDirectoryRecursive_calls logs}

removeDirectoryRecursive_addCall :: Path' Abs Dir' -> MockWritableMonadLogs -> MockWritableMonadLogs
removeDirectoryRecursive_addCall dir logs =
  logs {removeDirectoryRecursive_calls = dir : removeDirectoryRecursive_calls logs}

compileAndRenderTemplate_addCall ::
  Path' (Rel TemplatesDir) File' ->
  Aeson.Value ->
  MockWritableMonadLogs ->
  MockWritableMonadLogs
compileAndRenderTemplate_addCall path json logs =
  logs
    { compileAndRenderTemplate_calls =
        (path, json) : compileAndRenderTemplate_calls logs
    }

getLibsSourceDirAbsPath_addCall :: MockWritableMonadLogs -> MockWritableMonadLogs
getLibsSourceDirAbsPath_addCall logs =
  logs {getLibsSourceDirAbsPath_calls = () : getLibsSourceDirAbsPath_calls logs}
