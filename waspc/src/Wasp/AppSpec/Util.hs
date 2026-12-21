module Wasp.AppSpec.Util
  ( isPgBossJobExecutorUsed,
    getRoutePathFromRef,
    hasEntities,
  )
where

import Wasp.AppSpec (AppSpec)
import Wasp.AppSpec qualified as AS
import Wasp.AppSpec.Core.Ref qualified as AS.Ref
import Wasp.AppSpec.Job qualified as Job
import Wasp.AppSpec.Route qualified as AS.Route

isPgBossJobExecutorUsed :: AppSpec -> Bool
isPgBossJobExecutorUsed spec = any ((== Job.PgBoss) . Job.executor) (AS.getJobs spec)

getRoutePathFromRef :: AS.AppSpec -> AS.Ref.Ref AS.Route.Route -> String
getRoutePathFromRef spec ref = route.path
  where
    route = AS.resolveRef spec ref

hasEntities :: AppSpec -> Bool
hasEntities spec = not . null $ AS.getEntities spec
