{{={= =}=}}
import { makeJobSetup } from '{= jobExecutorImportPath =}'
{=& jobPerformFn.importStatement =}
{=& jobDefinition.importStatement =}

export const jobSetup = makeJobSetup({
  job: {= jobDefinition.importIdentifier =},
  jobFn: {= jobPerformFn.importIdentifier =},
})
