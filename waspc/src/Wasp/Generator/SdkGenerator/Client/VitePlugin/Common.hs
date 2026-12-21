module Wasp.Generator.SdkGenerator.Client.VitePlugin.Common
  ( virtualFilesDirInViteDir,
    clientEntryModuleId,
    routesModuleId,
    ssrEntryModuleId,
    clientEntryFile,
    routesFile,
    ssrEntryFile,
    spaFallbackFile,
  )
where

import StrongPath (Dir, File', Path, Path', Posix, Rel, reldir, relfile, relfileP)
import StrongPath qualified as SP
import Wasp.Generator.SdkGenerator.Common qualified as C
import Wasp.Generator.WebAppGenerator (WebAppViteBuildDir)

data VirtualFilesDir

virtualFilesDirInViteDir :: Path' (Rel C.ViteDir) (Dir VirtualFilesDir)
virtualFilesDirInViteDir = [reldir|virtual-files|]

clientEntryModuleId :: String
clientEntryModuleId = getVirtualWaspModuleId clientEntryFile

routesModuleId :: String
routesModuleId = getVirtualWaspModuleId routesFile

ssrEntryModuleId :: String
ssrEntryModuleId = getVirtualWaspModuleId ssrEntryFile

clientEntryFile :: Path' (Rel VirtualFilesDir) File'
clientEntryFile = [relfile|client-entry.tsx|]

routesFile :: Path' (Rel VirtualFilesDir) File'
routesFile = [relfile|routes.tsx|]

ssrEntryFile :: Path' (Rel VirtualFilesDir) File'
ssrEntryFile = [relfile|ssr-entry.tsx|]

spaFallbackFile :: Path Posix (Rel WebAppViteBuildDir) File'
spaFallbackFile = [relfileP|200.html|]

getVirtualWaspModuleId :: Path' (Rel VirtualFilesDir) File' -> String
getVirtualWaspModuleId virtualFile = "/@wasp/" ++ SP.fromRelFile virtualFile
