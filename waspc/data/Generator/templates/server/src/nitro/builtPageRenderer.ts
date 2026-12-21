import { defineHandler } from 'nitro/h3'
import spaFallbackPage from '#wasp/spa-fallback-page'

import { isPageRequest, makeNotFoundResponse } from './routes.js'

/**
 * Returns the app's page for the paths that don't have a prerendered page.
 * Nitro serves the prerendered ones as files.
 */
export default defineHandler((event) =>
  isPageRequest(event.req)
    ? new Response(spaFallbackPage, {
        headers: { 'Content-Type': 'text/html; charset=utf-8' },
      })
    : makeNotFoundResponse(),
)
