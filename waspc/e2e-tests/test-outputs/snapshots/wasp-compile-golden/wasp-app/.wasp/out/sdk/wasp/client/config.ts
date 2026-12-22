import { useSyncExternalStore } from 'react'
import { stripTrailingSlash, type ClientConfig } from '@wasp/lib-sdk-core'

// The server and the client share the same address, so the client reaches the
// server with paths.
const basePath = stripTrailingSlash(import.meta.env.BASE_URL)

// The app's address, if it was set when the app was built. Wasp uses it while
// prerendering and before the page hydrates, since it can't know the address
// before the page runs in a browser.
const buildTimeAppUrl: string | undefined =
  import.meta.env.WASP_WEB_CLIENT_URL || undefined

// PUBLIC API
export const config: ClientConfig = {
  apiUrl: basePath,
}

// PUBLIC API
export function useApiUrl(): string {
  return useSyncExternalStore(
    subscribeToNothing,
    () => window.location.origin + basePath,
    () => (buildTimeAppUrl ? stripTrailingSlash(buildTimeAppUrl) : basePath),
  )
}

// The address doesn't change while the page is open.
function subscribeToNothing(): () => void {
  return () => {}
}
