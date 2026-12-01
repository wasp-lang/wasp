{{={= =}=}}
import { deserialize } from '../core/serialization/index.js'
import { buildAndRegisterQuery, toKyOptions, useQuery } from '@wasp/lib-sdk-core/browser'
import type { QueryFunction, Query  } from '@wasp/lib-sdk-core'
import { api, handleApiError } from '../api/index.js'
import { HttpMethod } from '../client/index.js'
import type { AuthUser, AuthUserData } from './user.js'
import { makeAuthUserIfPossible } from './user.js'
import type { UseQueryResult } from '@tanstack/react-query'

// PUBLIC API
export const getMe: Query<void, AuthUser | null> = createUserGetter()

// PUBLIC API
export default function useAuth(): UseQueryResult<AuthUser | null> {
  return useQuery(getMe)
}

function createUserGetter(): Query<void, AuthUser | null> {
  const getMeRelativePath = 'auth/me'
  const getMeRoute = { method: HttpMethod.Get, path: `/${getMeRelativePath}` }
  const getMe: QueryFunction<void, AuthUser | null> = async (_args, options) =>  {
    try {
      const json = await api.get(getMeRoute.path, toKyOptions(options)).json()
      const userData = deserialize<AuthUserData | null>(json as any)
      return makeAuthUserIfPossible(userData)
    } catch (error) {
      throw handleApiError(error)
    }
  }

  return buildAndRegisterQuery(getMe, {
    queryCacheKey: [getMeRelativePath],
    queryRoute: getMeRoute,
    entitiesUsed: {=& entitiesGetMeDependsOn =},
  })
}
