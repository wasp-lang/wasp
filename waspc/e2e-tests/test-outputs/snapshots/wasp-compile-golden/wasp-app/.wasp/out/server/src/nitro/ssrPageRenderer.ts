import { defineHandler } from 'nitro/h3'
import { fetchViteEnv } from 'nitro/vite/runtime'

import { isPageRequest, makeNotFoundResponse } from './routes.js'

/**
 * Renders pages with the code from `ssr-entry.tsx`, in development and while
 * prerendering.
 *
 * NOTE: To prerender, Nitro bundles this file without Vite and its plugins. So
 * it can't use Vite's features, or import Wasp's or the user's code.
 */
export default defineHandler((event) =>
  isPageRequest(event.req)
    ? fetchViteEnv('ssr', event.req)
    : makeNotFoundResponse(),
)
