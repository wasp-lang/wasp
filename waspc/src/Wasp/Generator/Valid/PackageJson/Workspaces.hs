module Wasp.Generator.Valid.PackageJson.Workspaces
  ( workspacesValidator,
  )
where

import Data.Bool (bool)
import Data.List (intercalate)
import Data.Set qualified as S
import Wasp.ExternalConfig.Npm.PackageJson qualified as P
import Wasp.Generator.NpmWorkspaces qualified as NW
import Wasp.Util.TextStyle (styleCode, styleLiteral, styleUserProvidedValue)
import Wasp.Validator qualified as V

type WorkspaceName = String

requiredWorkspaces :: [WorkspaceName]
requiredWorkspaces = S.toList NW.requiredWorkspaceGlobs

forbiddenWorkspaces :: [WorkspaceName]
forbiddenWorkspaces = [".wasp/build/*"]

workspacesValidator :: V.Validator P.PackageJson
workspacesValidator =
  V.inField ("workspaces", fmap (.globs) . P.workspaces)
    $ maybe noWorkspacesDefinedError
    $ V.all
      [ requiredWorkspaceValidator,
        forbiddenWorkspaceValidator
      ]
  where
    requiredWorkspaceValidator :: V.Validator [WorkspaceName]
    requiredWorkspaceValidator =
      V.all $ makeWorkspaceIncludedValidator <$> requiredWorkspaces

    forbiddenWorkspaceValidator :: V.Validator [WorkspaceName]
    forbiddenWorkspaceValidator =
      V.all $ makeWorkspaceNotIncludedValidator <$> forbiddenWorkspaces

    noWorkspacesDefinedError =
      V.failure $
        "Wasp requires "
          ++ styleLiteral "workspaces"
          ++ " to have the value: "
          ++ styleCode ("[" ++ intercalate ", " (show <$> requiredWorkspaces) ++ "]")
          ++ "."

makeWorkspaceIncludedValidator :: WorkspaceName -> V.Validator [WorkspaceName]
makeWorkspaceIncludedValidator expectedWorkspace =
  bool missingWorkspaceError V.success
    . elem expectedWorkspace
  where
    missingWorkspaceError =
      V.failure $
        "Wasp requires workspace "
          ++ styleUserProvidedValue expectedWorkspace
          ++ " to be included."

makeWorkspaceNotIncludedValidator :: WorkspaceName -> V.Validator [WorkspaceName]
makeWorkspaceNotIncludedValidator forbiddenWorkspace =
  bool V.success forbiddenWorkspaceError
    . elem forbiddenWorkspace
  where
    forbiddenWorkspaceError =
      V.failure $
        "Wasp doesn't allow workspace "
          ++ styleUserProvidedValue forbiddenWorkspace
          ++ " to be included."
