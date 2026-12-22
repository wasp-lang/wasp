{{={= =}=}}
import type { JobSetup } from 'wasp/server/jobs/core/pgBoss'
{=# jobs =}
import { jobSetup as {= name =} } from '../{= name =}.js'
{=/ jobs =}

/** Includes the jobs that no other code uses, because they can have a schedule. */
export const allJobSetups: JobSetup[] = [
  {=# jobs =}
  {= name =},
  {=/ jobs =}
]
