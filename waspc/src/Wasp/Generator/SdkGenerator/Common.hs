module Wasp.Generator.SdkGenerator.Common where

import Data.Aeson qualified as Aeson
import Data.Maybe (fromJust)
import StrongPath
import StrongPath qualified as SP
import Wasp.AppSpec.Operation qualified as AS.Operation
import Wasp.Generator.Common (GeneratedAppDir)
import Wasp.Generator.FileDraft (FileDraft, createTemplateFileDraft)
import Wasp.Generator.Monad (Generator)
import Wasp.Generator.Templates (TemplatesDir)
import Wasp.Generator.WaspLibs.Common qualified as WaspLibsC
import Wasp.Util (toUpperFirst)
import Wasp.Util.StrongPath (invertRelDir)

data SdkRootDir

data SdkTemplatesDir

data ClientTemplatesDir

data ServerTemplatesDir

data ViteDir

mkTmplFdWithDstAndData ::
  Path' (Rel SdkTemplatesDir) File' ->
  Path' (Rel SdkRootDir) File' ->
  Maybe Aeson.Value ->
  FileDraft
mkTmplFdWithDstAndData relSrcPath relDstPath tmplData =
  createTemplateFileDraft
    (sdkRootDirInGeneratedAppDir </> relDstPath)
    (sdkTemplatesDirInTemplatesDir </> relSrcPath)
    tmplData

mkTmplFdWithData ::
  Path' (Rel SdkTemplatesDir) File' ->
  Aeson.Value ->
  FileDraft
mkTmplFdWithData relSrcPath tmplData =
  mkTmplFdWithDstAndData
    relSrcPath
    (castRel relSrcPath)
    (Just tmplData)

mkTmplFd :: Path' (Rel SdkTemplatesDir) File' -> FileDraft
mkTmplFd relSrcPath =
  mkTmplFdWithDstAndData
    relSrcPath
    (SP.castRel relSrcPath)
    Nothing

genFileCopy :: Path' (Rel SdkTemplatesDir) File' -> Generator FileDraft
genFileCopy = return . mkTmplFd

sdkRootDirInGeneratedAppDir :: Path' (Rel GeneratedAppDir) (Dir SdkRootDir)
sdkRootDirInGeneratedAppDir = [reldir|sdk/wasp|]

sdkTemplatesDirInTemplatesDir :: Path' (Rel TemplatesDir) (Dir SdkTemplatesDir)
sdkTemplatesDirInTemplatesDir = [reldir|sdk/wasp|]

makeSdkImportPath :: Path Posix (Rel SdkRootDir) File' -> Path Posix (Rel s) File'
makeSdkImportPath path = (fromJust . parseRelDirP $ sdkPackageName) </> path

clientTemplatesDirInSdkTemplatesDir :: Path' (Rel SdkTemplatesDir) (Dir ClientTemplatesDir)
clientTemplatesDirInSdkTemplatesDir = [reldir|client|]

serverTemplatesDirInSdkTemplatesDir :: Path' (Rel SdkTemplatesDir) (Dir ServerTemplatesDir)
serverTemplatesDirInSdkTemplatesDir = [reldir|server|]

getGenericOperationDefinitionTypeName :: AS.Operation.Operation -> String
getGenericOperationDefinitionTypeName = toUpperFirst . AS.Operation.getName

getRegisteredOperationTypeName :: AS.Operation.Operation -> String
getRegisteredOperationTypeName operation = "Registered" ++ getGenericOperationDefinitionTypeName operation

viteDirInSdkTemplatesDir :: Path' (Rel SdkTemplatesDir) (Dir ViteDir)
viteDirInSdkTemplatesDir = [reldir|client/vite|]

viteDirInSdkRootDir :: Path' (Rel SdkRootDir) (Dir ViteDir)
viteDirInSdkRootDir = SP.castRel viteDirInSdkTemplatesDir

vitePluginConfigFileInGeneratedAppDir :: Path' (Rel GeneratedAppDir) File'
vitePluginConfigFileInGeneratedAppDir =
  sdkRootDirInGeneratedAppDir </> viteDirInSdkRootDir </> [relfile|waspVitePluginConfig.json|]

sdkPackageName :: String
sdkPackageName = "wasp"

libsRootDirFromSdkDir :: Path' (Rel SdkRootDir) (Dir WaspLibsC.LibsRootDir)
libsRootDirFromSdkDir = invertRelDir sdkRootDirInGeneratedAppDir </> WaspLibsC.libsRootDirInGeneratedAppDir
