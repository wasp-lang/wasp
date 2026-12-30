module Wasp.AppSpec.Valid
  ( validateAppSpec,
    getApp,
    isAuthEnabled,
    isMcpEnabled,
    doesUserEntityContainField,
    getLowestNodeVersionUserAllows,
    getValidDbSystem,
  )
where

import Control.Monad (unless)
import Data.Bifunctor (first)
import Data.List (find, groupBy, intercalate, nub, sortBy)
import Data.Maybe (fromMaybe, isJust, isNothing)
import Text.Parsec qualified as P
import Wasp.AppSpec (AppSpec)
import Wasp.AppSpec qualified as AS
import Wasp.AppSpec.Action qualified as AS.Action
import Wasp.AppSpec.Api qualified as AS.Api
import Wasp.AppSpec.ApiNamespace qualified as AS.ApiNamespace
import Wasp.AppSpec.App (App)
import Wasp.AppSpec.App qualified as AS.App
import Wasp.AppSpec.App qualified as App
import Wasp.AppSpec.App.Auth qualified as Auth
import Wasp.AppSpec.App.Client qualified as Client
import Wasp.AppSpec.App.Db qualified as AS.Db
import Wasp.AppSpec.App.EmailSender qualified as AS.EmailSender
import Wasp.AppSpec.App.Wasp qualified as Wasp
import Wasp.AppSpec.Core.Decl (getDeclName, takeDecls)
import Wasp.AppSpec.Core.IsDecl (IsDecl (declName))
import Wasp.AppSpec.Entity qualified as Entity
import Wasp.AppSpec.Identifier (isValidWaspIdentifier)
import Wasp.AppSpec.Job qualified as AS.Job
import Wasp.AppSpec.Operation qualified as AS.Operation
import Wasp.AppSpec.Page qualified as Page
import Wasp.AppSpec.Query qualified as AS.Query
import Wasp.AppSpec.Route qualified as Route
import Wasp.AppSpec.Util (isPgBossJobExecutorUsed)
import Wasp.AppSpec.Valid.Mcp (validateMcp)
import Wasp.Node.Version (oldestWaspSupportedNodeVersion)
import Wasp.Node.Version qualified as V
import Wasp.Psl.Ast.Model qualified as Psl.Model
import Wasp.Psl.Db qualified as Psl.Db
import Wasp.Psl.Util qualified as Psl.Util
import Wasp.Psl.Valid (getValidDbSystemFromPrismaSchema)
import Wasp.SemanticVersion qualified as SV
import Wasp.SemanticVersion.VersionBound qualified as SVB
import Wasp.Util (findDuplicateElems, indent, isBlank, isCapitalized)
import Wasp.Util.InstallMethod (getInstallationCommand, legacyVersionsNote)
import Wasp.Util.TextStyle (styleLiteral, styleUserProvidedValue)
import Wasp.Util.WebRouterPath (doesConcretePathMatchRoutePattern, pathHasDynamicSegments)
import Wasp.Valid (ValidationError (..))
import Wasp.Version qualified as WV

validateAppSpec :: AppSpec -> [ValidationError]
validateAppSpec spec =
  case validateExactlyOneAppExists spec of
    Just err -> [err]
    Nothing
      -- The other checks name the declarations, so they wait until each has a name.
      | any (isBlank . getDeclName) spec.decls -> validateDeclarationNames spec
      | otherwise ->
          -- NOTE: We check these only if App exists because they all rely on it existing.
          concat
            [ validateWasp spec,
              validateAppAuthIsSetIfAnyPageRequiresAuth spec,
              validateUserEntity spec,
              validateOnlyEmailOrUsernameAndPasswordAuthIsUsed spec,
              validateEmailSenderIsDefinedIfEmailAuthIsUsed spec,
              validateDummyEmailSenderIsNotUsedInProduction spec,
              validateDbIsPostgresIfPgBossUsed spec,
              validateApiRoutesAreUnique spec,
              validateApiNamespacePathsAreUnique spec,
              validateOperationEntitiesAreUnique spec,
              validateUniqueDeclarationNames spec,
              validateDeclarationNames spec,
              validateWebAppBaseDir spec,
              validateUserNodeVersionRange spec,
              validateAtLeastOneRoute spec,
              validatePrerenderRoutes spec,
              validateMcp spec (getApp spec)
            ]

validateExactlyOneAppExists :: AppSpec -> Maybe ValidationError
validateExactlyOneAppExists spec =
  case AS.takeDecls @App spec.decls of
    [] -> Just $ GenericValidationError $ "You are missing an " ++ styleLiteral "app" ++ " declaration in your Wasp app."
    [_] -> Nothing
    apps ->
      Just
        $ GenericValidationError
        $ "You have more than one " ++ styleLiteral "app" ++ " declaration in your Wasp app. You have " ++ show (length apps) ++ "."

validateWasp :: AppSpec -> [ValidationError]
validateWasp = validateWaspVersion . Wasp.version . App.wasp . getApp

validateWaspVersion :: String -> [ValidationError]
validateWaspVersion specWaspVersionStr = eitherUnitToErrorList $ do
  specWaspVersionRange <- first parseErrorToValidationError $ SV.parseRange specWaspVersionStr
  unless (SV.isVersionInRange WV.waspVersion specWaspVersionRange) $
    Left (incompatibleVersionError WV.waspVersion specWaspVersionRange)
  where
    -- Currently the 'ParseError' does not give user-friendly information,
    -- so we discard it for a generic error.
    parseErrorToValidationError :: P.ParseError -> ValidationError
    parseErrorToValidationError _err =
      GenericValidationError $
        unlines
          [ "Invalid Wasp version requirement: " ++ styleUserProvidedValue specWaspVersionStr,
            "Make sure to use a " ++ styleLiteral "npm" ++ "-compatible version range.",
            "For example: "
              ++ styleUserProvidedValue (show $ SV.backwardsCompatibleWith WV.waspVersion)
              ++ ", "
              ++ styleUserProvidedValue (show $ SV.approximatelyEquivalentTo WV.waspVersion)
              ++ " or "
              ++ styleUserProvidedValue (show $ SV.eq WV.waspVersion)
          ]

    incompatibleVersionError :: SV.Version -> SV.Range -> ValidationError
    incompatibleVersionError actualVersion expectedVersionRange =
      GenericValidationError $
        unlines
          [ "Your Wasp version does not match the app's requirements.",
            "You are running Wasp " ++ styleLiteral (show actualVersion) ++ ".",
            "This app requires Wasp " ++ styleLiteral (show expectedVersionRange) ++ ".",
            "To install a specific version of Wasp, do:",
            indent 2 $ styleLiteral $ getInstallationCommand $ Just "x.y.z",
            "where " ++ styleLiteral "x.y.z" ++ " is your desired version.",
            legacyVersionsNote,
            "Check " ++ styleLiteral "https://github.com/wasp-lang/wasp/releases" ++ " for the list of valid versions."
          ]

    eitherUnitToErrorList :: Either e () -> [e]
    eitherUnitToErrorList (Left e) = [e]
    eitherUnitToErrorList (Right ()) = []

validateUserEntity :: AppSpec -> [ValidationError]
validateUserEntity spec =
  case (getApp spec).auth of
    Nothing -> []
    Just auth ->
      case Entity.getIdField userEntity of
        Nothing -> [userEntityMissingIdFieldError]
        Just idField ->
          if Psl.Util.doesPslFieldHaveAttribute "default" idField
            then []
            else [userEntityIdFieldMissingDefaultAttrError]
      where
        userEntity = AS.resolveRef spec auth.userEntity
        userEntityName = Entity.getName userEntity

        userEntityMissingIdFieldError = GenericValidationError $ "Entity " ++ styleUserProvidedValue userEntityName ++ " (referenced by " ++ styleLiteral "app.auth.userEntity" ++ ") must have an ID field (specified with the " ++ styleLiteral "@id" ++ " attribute)"
        userEntityIdFieldMissingDefaultAttrError = GenericValidationError $ "Entity " ++ styleUserProvidedValue userEntityName ++ " (referenced by " ++ styleLiteral "app.auth.userEntity" ++ ") must have an ID field (specified with the " ++ styleLiteral "@id" ++ " attribute) with a default value"

validateAppAuthIsSetIfAnyPageRequiresAuth :: AppSpec -> [ValidationError]
validateAppAuthIsSetIfAnyPageRequiresAuth spec =
  [ GenericValidationError $
      "Expected " ++ styleLiteral "app.auth" ++ " to be defined since there are Pages with " ++ styleLiteral "authRequired" ++ " set to " ++ styleLiteral "true" ++ "."
  | anyPageRequiresAuth && not (isAuthEnabled spec)
  ]
  where
    anyPageRequiresAuth = any ((== Just True) . Page.authRequired) (AS.getPages spec)

validateOnlyEmailOrUsernameAndPasswordAuthIsUsed :: AppSpec -> [ValidationError]
validateOnlyEmailOrUsernameAndPasswordAuthIsUsed spec =
  case (getApp spec).auth of
    Nothing -> []
    Just auth ->
      [ GenericValidationError $
          "Expected " ++ styleLiteral "app.auth" ++ " to use either email or username and password authentication, but not both."
      | areBothAuthMethodsUsed
      ]
      where
        areBothAuthMethodsUsed = Auth.isEmailAuthEnabled auth && Auth.isUsernameAndPasswordAuthEnabled auth

validateDbIsPostgresIfPgBossUsed :: AppSpec -> [ValidationError]
validateDbIsPostgresIfPgBossUsed spec =
  [ GenericValidationError
      ("The database provider in the " ++ styleLiteral "schema.prisma" ++ " file must be " ++ styleUserProvidedValue Psl.Db.dbProviderPostgresqlStringLiteral ++ " since there are jobs with " ++ styleLiteral "executor" ++ " set to " ++ styleUserProvidedValue "PgBoss" ++ ".")
  | isPgBossJobExecutorUsed spec && not (isPostgresUsed spec)
  ]

validateEmailSenderIsDefinedIfEmailAuthIsUsed :: AppSpec -> [ValidationError]
validateEmailSenderIsDefinedIfEmailAuthIsUsed spec = case app.auth of
  Nothing -> []
  Just auth ->
    if Auth.isEmailAuthEnabled auth && isNothing app.emailSender
      then [GenericValidationError $ styleLiteral "app.emailSender" ++ " must be specified when using email auth. You can use the " ++ styleUserProvidedValue "Dummy" ++ " email sender for development purposes."]
      else []
  where
    app = getApp spec

validateDummyEmailSenderIsNotUsedInProduction :: AppSpec -> [ValidationError]
validateDummyEmailSenderIsNotUsedInProduction spec =
  if AS.isProduction spec && isDummyEmailSenderUsed
    then [GenericValidationError $ styleLiteral "app.emailSender" ++ " must not be set to " ++ styleUserProvidedValue "Dummy" ++ " when building for production."]
    else []
  where
    isDummyEmailSenderUsed = maybe False AS.EmailSender.isDummyEmailSender app.emailSender
    app = getApp spec

validateApiRoutesAreUnique :: AppSpec -> [ValidationError]
validateApiRoutesAreUnique spec =
  if null groupsOfConflictingRoutes
    then []
    else [GenericValidationError $ styleLiteral "api" ++ " routes must be unique. Duplicates: " ++ intercalate ", " (describeRoutes <$> groupsOfConflictingRoutes)]
  where
    apiRoutes = AS.Api.httpRoute <$> AS.getApis spec
    groupsOfConflictingRoutes = filter ((> 1) . length) (groupBy routesHaveConflictingDefinitions $ sortBy routeComparator apiRoutes)

    describeRoutes = intercalate " and " . map (\(method, path) -> styleLiteral (show method) ++ " " ++ styleUserProvidedValue path) . nub

    routeComparator :: (AS.Api.HttpMethod, String) -> (AS.Api.HttpMethod, String) -> Ordering
    routeComparator l r | routesHaveConflictingDefinitions l r = EQ
    routeComparator l r = compare l r

    -- Two routes have conflicting definitions if they define the same thing twice,
    -- so we don't know which definition to use. This can happen if they are exactly
    -- the same (path and method) or if they have the same paths and one has ALL for a method.
    routesHaveConflictingDefinitions :: (AS.Api.HttpMethod, String) -> (AS.Api.HttpMethod, String) -> Bool
    routesHaveConflictingDefinitions (lMethod, lPath) (rMethod, rPath) =
      lPath == rPath && (lMethod == rMethod || AS.Api.ALL `elem` [lMethod, rMethod])

validateApiNamespacePathsAreUnique :: AppSpec -> [ValidationError]
validateApiNamespacePathsAreUnique spec =
  if null duplicatePaths
    then []
    else [GenericValidationError $ styleLiteral "apiNamespace" ++ " paths must be unique. Duplicates: " ++ intercalate ", " (map styleUserProvidedValue duplicatePaths)]
  where
    namespacePaths = AS.ApiNamespace.path <$> AS.getApiNamespaces spec
    duplicatePaths = findDuplicateElems namespacePaths

validateOperationEntitiesAreUnique :: AppSpec -> [ValidationError]
validateOperationEntitiesAreUnique spec =
  concatMap validateOperation (AS.getOperations spec)
  where
    validateOperation :: AS.Operation.Operation -> [ValidationError]
    validateOperation operation = case findDuplicateElems entityNames of
      [] -> []
      duplicateEntityNames ->
        [ GenericValidationError $
            "The "
              ++ describeOperation operation
              ++ " lists the same entity more than once in its "
              ++ styleLiteral "entities"
              ++ " list: "
              ++ intercalate ", " (map styleUserProvidedValue duplicateEntityNames)
              ++ ". Please remove the duplicate entity references."
        ]
      where
        entityNames = maybe [] (map AS.refName) (AS.Operation.getEntities operation)

    describeOperation :: AS.Operation.Operation -> String
    describeOperation (AS.Operation.QueryOp query) = "query " ++ styleUserProvidedValue query.name
    describeOperation (AS.Operation.ActionOp action) = "action " ++ styleUserProvidedValue action.name

{- ORMOLU_DISABLE -}
-- *** MAKE SURE TO UPDATE: Unit tests in `AppSpec.ValidTest` module named "duplicate declarations validation"
-- to include the new declaration type.
{- ORMOLU_ENABLE -}
validateUniqueDeclarationNames :: AppSpec -> [ValidationError]
validateUniqueDeclarationNames spec =
  concat
    [ checkIfDeclarationsAreUnique "page" (AS.getPages spec),
      checkIfDeclarationsAreUnique "route" (AS.getRoutes spec),
      checkIfDeclarationsAreUnique "action" (AS.getActions spec),
      checkIfDeclarationsAreUnique "query" (AS.getQueries spec),
      checkIfDeclarationsAreUnique "api" (AS.getApis spec),
      checkIfDeclarationsAreUnique "apiNamespace" (AS.getApiNamespaces spec),
      checkIfDeclarationsAreUnique "entity" (AS.getEntities spec),
      checkIfDeclarationsAreUnique "job" (AS.getJobs spec)
    ]
  where
    checkIfDeclarationsAreUnique :: (IsDecl a) => String -> [a] -> [ValidationError]
    checkIfDeclarationsAreUnique declTypeName decls = case duplicateDeclNames of
      [] -> []
      (firstDuplicateDeclName : _) ->
        [ GenericValidationError $
            "There are duplicate "
              ++ styleLiteral declTypeName
              ++ " declarations with name "
              ++ styleUserProvidedValue firstDuplicateDeclName
              ++ "."
        ]
      where
        duplicateDeclNames :: [String]
        duplicateDeclNames = findDuplicateElems $ map declName decls

validateDeclarationNames :: AppSpec -> [ValidationError]
validateDeclarationNames spec =
  concat
    [ declNameIsNotAValidIdentifierErrorMessage,
      capitalizedOperationsErrorMessage,
      capitalizedJobsErrorMessage,
      nonCapitalizedEntitiesErrorMessage
    ]
  where
    capitalizedOperationsErrorMessage =
      let capitalizedOperationNames = filter isCapitalized $ map AS.Operation.getName $ AS.getOperations spec
       in case capitalizedOperationNames of
            [] -> []
            _ ->
              [ GenericValidationError $
                  "Operation names must start with a lowercase letter. Please rename operations: "
                    ++ intercalate ", " (map styleUserProvidedValue capitalizedOperationNames)
                    ++ "."
              ]

    capitalizedJobsErrorMessage =
      let capitalizedJobNames = filter isCapitalized $ map AS.Job.name $ AS.getJobs spec
       in case capitalizedJobNames of
            [] -> []
            _ ->
              [ GenericValidationError $
                  "Job names must start with a lowercase letter. Please rename jobs: "
                    ++ intercalate ", " (map styleUserProvidedValue capitalizedJobNames)
                    ++ "."
              ]

    nonCapitalizedEntitiesErrorMessage =
      let nonCapitalizedEntityNames = filter (not . isCapitalized) $ map Entity.getName $ AS.getEntities spec
       in case nonCapitalizedEntityNames of
            [] -> []
            _ ->
              [ GenericValidationError $
                  "Entity names must start with an uppercase letter. Please rename entities: "
                    ++ intercalate ", " (map styleUserProvidedValue nonCapitalizedEntityNames)
                    ++ "."
              ]

    declNameIsNotAValidIdentifierErrorMessage =
      {-
        Declaration names come from TypeScript strings and can still be
        anything by this point. Keeping this check with similar AppSpec
        validations gives every spec runtime the same identifier rules.

        It would be more consistent to perform this check much earlier,
        probably in TypeScript. We decided to put it here because:
        - This is where we keep similar AppSpec validations.
        - Keeping the rule in Haskell avoids duplicating it in TypeScript and
          potential future spec runtimes.
      -}
      let invalidIdentifierDeclNames = filter (not . isValidWaspIdentifier) $ map getDeclName spec.decls
          describeDeclName name
            | isBlank name = "the declaration with an empty name"
            | otherwise = styleUserProvidedValue name
          waspIdentifierNameRules =
            [ "must start with a letter or an underscore",
              "must contain only letters, numbers, or underscores",
              "must not be a Wasp keyword"
            ]
       in case invalidIdentifierDeclNames of
            [] -> []
            _ ->
              [ GenericValidationError
                  $ intercalate "\n"
                  $ ("Please rename: " ++ intercalate ", " (map describeDeclName invalidIdentifierDeclNames) ++ ". Each declaration name:")
                    : map (indent 2 . ("- " ++)) waspIdentifierNameRules
              ]

validateWebAppBaseDir :: AppSpec -> [ValidationError]
validateWebAppBaseDir spec = case maybeBaseDir of
  Just baseDir
    | not (startsWithSlash baseDir) ->
        [GenericValidationError $ "The " ++ styleLiteral "app.client.baseDir" ++ " should start with a slash e.g. " ++ styleUserProvidedValue "/test"]
  _anyOtherCase -> []
  where
    maybeBaseDir = Client.baseDir =<< (getApp spec).client

    startsWithSlash :: String -> Bool
    startsWithSlash ('/' : _) = True
    startsWithSlash _ = False

validateUserNodeVersionRange :: AppSpec -> [ValidationError]
validateUserNodeVersionRange spec =
  concat
    [ checkUserRangeIsInWaspRange,
      checkUserRangeDoesNotAllowMajorChanges
    ]
  where
    userRange = AS.userNodeVersionRange spec

    checkUserRangeIsInWaspRange :: [ValidationError]
    checkUserRangeIsInWaspRange =
      if not (V.isRangeInWaspSupportedRange userRange)
        then
          [ GenericValidationError $
              "Your app's Node version range ("
                <> styleLiteral (show userRange)
                <> ") allows versions lower than "
                <> styleLiteral (show oldestWaspSupportedNodeVersion)
                <> "."
                <> " Wasp only works with Node "
                <> styleLiteral (">= " <> show oldestWaspSupportedNodeVersion)
                <> "."
          ]
        else []

    checkUserRangeDoesNotAllowMajorChanges :: [ValidationError]
    checkUserRangeDoesNotAllowMajorChanges =
      if SV.doesVersionRangeAllowMajorChanges userRange
        then
          [ GenericValidationWarning $
              "Your app's Node version range ("
                <> styleLiteral (show userRange)
                <> ") allows breaking changes."
                <> " To ensure consistency between development and production environments,"
                <> " we recommend you narrow down your Node version range to not allow breaking changes."
          ]
        else []

validateAtLeastOneRoute :: AppSpec -> [ValidationError]
validateAtLeastOneRoute spec =
  if null routes
    then
      [ GenericValidationError $
          "You must have at least one route in your app. You can add it using the " ++ styleLiteral "route" ++ " declaration."
      ]
    else []
  where
    routes = AS.getRoutes spec

validatePrerenderRoutes :: AppSpec -> [ValidationError]
validatePrerenderRoutes spec =
  concatMap validatePrerenderRoute prerenderRoutes
  where
    -- Routes that prerender at least one path.
    prerenderRoutes = filter (not . null . prerenderPaths) (AS.getRoutes spec)

    validatePrerenderRoute route =
      concatMap (validatePrerenderPath route) (prerenderPaths route)
        ++ [ GenericValidationError $
               "Route "
                 ++ styleUserProvidedValue route.name
                 ++ " has prerendering enabled but its page has "
                 ++ styleLiteral "authRequired"
                 ++ " set to "
                 ++ styleLiteral "true"
                 ++ "."
                 ++ " Prerendered routes cannot require authentication."
           | pageRequiresAuth (getPage route)
           ]

    validatePrerenderPath route path
      | pathHasDynamicSegments path =
          [ GenericValidationError $
              "Route "
                ++ styleUserProvidedValue route.name
                ++ " lists prerender path ("
                ++ styleUserProvidedValue path
                ++ ") which contains dynamic segments. Prerender paths must be fully static."
          ]
      | not (doesConcretePathMatchRoutePattern route.path path) =
          [ GenericValidationError $
              "Route "
                ++ styleUserProvidedValue route.name
                ++ " lists prerender path ("
                ++ styleUserProvidedValue path
                ++ ") which does not match the route's path pattern ("
                ++ styleUserProvidedValue route.path
                ++ ")."
          ]
      | otherwise = []

    prerenderPaths = Route.prerender
    pageRequiresAuth page = page.authRequired == Just True

    getPage route = AS.resolveRef spec route.to

-- | This function assumes that @AppSpec@ it operates on was validated beforehand (with @validateAppSpec@ function).
-- TODO: It would be great if we could ensure this at type level, but we decided that was too much work for now.
--   Check https://github.com/wasp-lang/wasp/pull/455 for considerations on this and analysis of different approaches.
getApp :: AppSpec -> App
getApp spec = case takeDecls @App spec.decls of
  [app] -> app
  apps ->
    error $
      ("Expected exactly 1 'app' declaration in your wasp code, but you have " ++ show (length apps) ++ ".")
        ++ " This should never happen as it should have been caught during validation of AppSpec."

-- | This function assumes that @AppSpec@ it operates on was validated beforehand (with @validateAppSpec@ function).
isAuthEnabled :: AppSpec -> Bool
isAuthEnabled spec = isJust (getApp spec).auth

-- | This function assumes that @AppSpec@ it operates on was validated beforehand (with @validateAppSpec@ function).
isMcpEnabled :: AppSpec -> Bool
isMcpEnabled spec = isJust (App.mcp $ getApp spec)

getValidDbSystem :: AppSpec -> AS.Db.DbSystem
getValidDbSystem = getValidDbSystemFromPrismaSchema . AS.prismaSchema

-- | This function assumes that @AppSpec@ it operates on was validated beforehand (with @validateAppSpec@ function).
isPostgresUsed :: AppSpec -> Bool
isPostgresUsed = (AS.Db.PostgreSQL ==) . getValidDbSystem

-- | This function assumes that @AppSpec@ it operates on was validated beforehand (with @validateAppSpec@ function).
-- If there is no user entity, it returns Nothing.
doesUserEntityContainField :: AppSpec -> String -> Maybe Bool
doesUserEntityContainField spec fieldName = do
  auth <- (getApp spec).auth
  let userEntity = AS.resolveRef spec auth.userEntity
  let userEntityFields = Entity.getFields userEntity
  Just $ isJust $ findFieldByName fieldName userEntityFields

findFieldByName :: String -> [Psl.Model.Field] -> Maybe Psl.Model.Field
findFieldByName name = find ((== name) . Psl.Model.name)

-- | This function assumes that @AppSpec@ it operates on was validated beforehand (with @validateAppSpec@ function).
-- Example: If user specified their node version range to be [22.12, 24), then this function will return 22.12.
getLowestNodeVersionUserAllows :: AppSpec -> SV.Version
getLowestNodeVersionUserAllows spec =
  fromMaybe (error "This should never happen: user Node version range lower bound is Inf")
    $ SVB.versionFromBound
    $ fst
    $ SVB.versionBounds
    $ AS.userNodeVersionRange spec
