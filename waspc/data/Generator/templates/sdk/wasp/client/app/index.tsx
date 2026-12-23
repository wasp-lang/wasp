{{={= =}=}}
// PRIVATE API (web-app)
export { WaspApp } from './components/WaspApp'

// PRIVATE API (web-app)
export {
  listenForUncaughtClientErrors,
  registerClientOnErrorFn,
  reportClientError,
  reportRenderError,
} from "@wasp/client";

{=# isAuthEnabled =}
// PRIVATE API (web-app)
export { createAuthRequiredPage } from './pages/createAuthRequiredPage'
{=/ isAuthEnabled =}
