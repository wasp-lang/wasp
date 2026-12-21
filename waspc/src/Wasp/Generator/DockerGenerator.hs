module Wasp.Generator.DockerGenerator
  ( genDockerFiles,
    genDockerfile,
    compileAndRenderDockerfile,
    clientEnvBuildArgName,
  )
where

import Data.Aeson (object, (.=))
import Data.List.NonEmpty (NonEmpty)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import StrongPath (File', Path', Rel, relfile, (</>))
import StrongPath qualified as SP
import Wasp.AppSpec (AppSpec)
import Wasp.AppSpec qualified as AS
import Wasp.AppSpec.Util (hasEntities)
import Wasp.AppSpec.Valid (getLowestNodeVersionUserAllows)
import Wasp.Generator.Common (GeneratedAppDir)
import Wasp.Generator.DbGenerator.Common (dbSchemaFileInGeneratedAppDir)
import Wasp.Generator.FileDraft (FileDraft (..), createTemplateFileDraft)
import Wasp.Generator.FileDraft.TemplateFileDraft qualified as TmplFD
import Wasp.Generator.Monad (Generator, GeneratorError, runGenerator)
import Wasp.Generator.Templates (TemplatesDir, compileAndRenderTemplate)
import Wasp.Generator.WebAppGenerator (builtAppDirInWaspProjectDir, builtServerDirInWaspProjectDir)
import Wasp.Project.Common (generatedAppDirInWaspProjectDir)

genDockerFiles :: AppSpec -> Generator [FileDraft]
genDockerFiles spec = sequence [genDockerfile spec, genDockerignore spec]

-- TODO: Inject paths to server and db files/dirs, right now they are hardcoded in the templates.
genDockerfile :: AppSpec -> Generator FileDraft
genDockerfile spec =
  return $
    createTemplateFileDraft
      ([relfile|Dockerfile|] :: Path' (Rel GeneratedAppDir) File')
      ([relfile|Dockerfile|] :: Path' (Rel TemplatesDir) File')
      ( Just $
          object
            [ "usingPrisma" .= hasEntities spec,
              "dbSchemaFile" .= SP.fromRelFile (generatedAppDirInWaspProjectDir </> dbSchemaFileInGeneratedAppDir),
              "builtAppDir" .= SP.fromRelDir builtAppDirInWaspProjectDir,
              "builtServerDir" .= SP.fromRelDir builtServerDirInWaspProjectDir,
              "clientEnvBuildArgName" .= clientEnvBuildArgName,
              "shutdownTimeoutSeconds" .= shutdownTimeoutSeconds,
              "nodeVersion" .= show (getLowestNodeVersionUserAllows spec),
              "userDockerfile" .= fromMaybe "" spec.userDockerfileContents
            ]
      )

-- | The Docker build argument with the env vars of the client, in the format of
-- a @.env@ file. The Vite plugin in \@wasp/lib-client reads it, so
-- keep the name in sync.
clientEnvBuildArgName :: String
clientEnvBuildArgName = "WASP_CLIENT_ENV"

-- | Longer than the 20 seconds that running jobs get to finish.
shutdownTimeoutSeconds :: Int
shutdownTimeoutSeconds = 25

genDockerignore :: AppSpec -> Generator FileDraft
genDockerignore _ =
  return $
    createTemplateFileDraft
      ([relfile|.dockerignore|] :: Path' (Rel GeneratedAppDir) File')
      ([relfile|dockerignore|] :: Path' (Rel TemplatesDir) File')
      Nothing

-- | Helper to return what the Dockerfile content will be based on the AppSpec.
compileAndRenderDockerfile :: AppSpec -> IO (Either (NonEmpty GeneratorError) Text)
compileAndRenderDockerfile spec = do
  let (_, generatorResult) = runGenerator $ genDockerfile spec
  case generatorResult of
    Left generatorErrors -> return $ Left generatorErrors
    Right (FileDraftTemplateFd draft) -> do
      content <- compileAndRenderTemplate draft.srcPathInTmplDir (fromMaybe (object []) draft.tmplData)
      return $ Right content
    Right _ -> error "Attempted to display Dockerfile, but it was not a Template FileDraft!"
