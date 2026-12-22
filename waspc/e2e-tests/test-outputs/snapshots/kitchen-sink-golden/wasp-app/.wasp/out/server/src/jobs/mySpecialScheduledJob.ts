import { makeJobSetup } from 'wasp/server/jobs/core/pgBoss'
import { mySpecialScheduledJob } from "../../../../../src/features/jobs/bar"
import { mySpecialScheduledJob as _waspJobDefinition } from "wasp/server/jobs"

export const jobSetup = makeJobSetup({
  job: _waspJobDefinition,
  jobFn: mySpecialScheduledJob,
})
