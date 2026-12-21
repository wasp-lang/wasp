import type { JobSetup } from 'wasp/server/jobs/core/pgBoss'
import { jobSetup as uppercaseTextJob } from '../uppercaseTextJob.js'
import { jobSetup as mySpecialJob } from '../mySpecialJob.js'
import { jobSetup as mySpecialScheduledJob } from '../mySpecialScheduledJob.js'

/** Includes the jobs that no other code uses, because they can have a schedule. */
export const allJobSetups: JobSetup[] = [
  uppercaseTextJob,
  mySpecialJob,
  mySpecialScheduledJob,
]
