import { makeJobSetup } from 'wasp/server/jobs/core/pgBoss'
import { mySpecialJob } from "../../../../../src/features/jobs/bar"
import { mySpecialJob as _waspJobDefinition } from "wasp/server/jobs"

export const jobSetup = makeJobSetup({
  job: _waspJobDefinition,
  jobFn: mySpecialJob,
})
