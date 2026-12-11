{{={= =}=}}
/**
 * This module augments SDK's `Register` type with the user project types.
 */

// The import ensures the module is always loaded into the bundle.
// Otherwise, module augmentation can fail if it wasn't loaded.
import "wasp/types"

declare module "wasp/types" {
  interface Register {
    {=# prismaSetupFn.isDefined =}
    prismaSetupFn: typeof {=& prismaSetupFn.dynamicImportExpression =}
    {=/ prismaSetupFn.isDefined =}
    {=# serverEnvValidationSchema.isDefined =}
    serverEnvValidationSchema: typeof {=& serverEnvValidationSchema.dynamicImportExpression =}
    {=/ serverEnvValidationSchema.isDefined =}
    {=# clientEnvValidationSchema.isDefined =}
    clientEnvValidationSchema: typeof {=& clientEnvValidationSchema.dynamicImportExpression =}
    {=/ clientEnvValidationSchema.isDefined =}
    {=# webSocketFn.isDefined =}
    webSocketFn: typeof {=& webSocketFn.dynamicImportExpression =}
    {=/ webSocketFn.isDefined =}
    {=# emailUserSignupFields.isDefined =}
    emailUserSignupFields: typeof {=& emailUserSignupFields.dynamicImportExpression =}
    {=/ emailUserSignupFields.isDefined =}
    {=# passwordValidationSchema.isDefined =}
    passwordValidationSchema: typeof {=& passwordValidationSchema.dynamicImportExpression =}
    {=/ passwordValidationSchema.isDefined =}
    {=# usernameAndPasswordUserSignupFields.isDefined =}
    usernameAndPasswordUserSignupFields: typeof {=& usernameAndPasswordUserSignupFields.dynamicImportExpression =}
    {=/ usernameAndPasswordUserSignupFields.isDefined =}
    operations: {
    {=# operations =}
      '{= operationName =}': typeof {=& jsFn.dynamicImportExpression =}
    {=/ operations =}
    }
  }
}
