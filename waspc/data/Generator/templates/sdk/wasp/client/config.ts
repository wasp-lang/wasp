import { stripTrailingSlash, type ClientConfig } from '@wasp/lib-sdk-core'

// The server and the client share the same address. We don't know which one
// when building the app or rendering its pages, only in the browser.
const origin = typeof window === 'undefined' ? '' : window.location.origin

// PUBLIC API
export const config: ClientConfig = {
  apiUrl: origin + stripTrailingSlash(import.meta.env.BASE_URL),
}
