module Wasp.Generator.SdkGenerator.Client.VitePlugin.Common
  ( virtualFilesFilesDirInViteDir,
    clientEntryPointPath,
    routesEntryPointPath,
    ssrEntryPointPath,
    clientEntryPointFile,
    routesEntryPointFile,
    ssrEntryPointFile,
    spaFallbackFile,
  )
where

import StrongPath (Dir, File', Path, Path', Posix, Rel, reldir, relfile, relfileP)
import StrongPath qualified as SP
import Wasp.Generator.SdkGenerator.Common qualified as C
import Wasp.Generator.WebAppGenerator (WebAppViteBuildDir)

data VirtualFilesFilesDir

virtualFilesFilesDirInViteDir :: Path' (Rel C.ViteDir) (Dir VirtualFilesFilesDir)
virtualFilesFilesDirInViteDir = [reldir|virtual-files/files|]

clientEntryPointPath :: String
clientEntryPointPath = getVirtualFileId clientEntryPointFile

routesEntryPointPath :: String
routesEntryPointPath = getVirtualFileId routesEntryPointFile

ssrEntryPointPath :: String
ssrEntryPointPath = getVirtualFileId ssrEntryPointFile

clientEntryPointFile :: Path' (Rel VirtualFilesFilesDir) File'
clientEntryPointFile = [relfile|client-entry.tsx|]

routesEntryPointFile :: Path' (Rel VirtualFilesFilesDir) File'
routesEntryPointFile = [relfile|routes.tsx|]

ssrEntryPointFile :: Path' (Rel VirtualFilesFilesDir) File'
ssrEntryPointFile = [relfile|ssr-entry.tsx|]

spaFallbackFile :: Path Posix (Rel WebAppViteBuildDir) File'
spaFallbackFile = [relfileP|200.html|]

-- | The Vite plugin finds a virtual file by the basename of its ID.
getVirtualFileId :: Path' (Rel VirtualFilesFilesDir) File' -> String
getVirtualFileId virtualFile = "/@wasp/" ++ SP.fromRelFile virtualFile
