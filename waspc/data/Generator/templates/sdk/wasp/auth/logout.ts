{{={= =}=}}
import { api, handleApiError, removeLocalUserData } from '../api/index.js'
import { invalidateAndRemoveQueries } from '@wasp/lib-client'

// PUBLIC API
export default async function logout(): Promise<void> {
  try {
    await api.post('{= logoutPath =}')
  } catch (error: unknown) {
    throw handleApiError(error)
  } finally {
    // Even if the logout request fails, we still want to remove the local user data
    // in case the logout failed because of a network error and the user walked away
    // from the computer.
    removeLocalUserData()

    // TODO(filip): We are currently invalidating and removing  all the queries, but
    // we should remove only the non-public, user-dependent ones.
    await invalidateAndRemoveQueries()
  }
}
