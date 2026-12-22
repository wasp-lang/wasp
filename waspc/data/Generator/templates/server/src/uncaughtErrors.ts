{{={= =}=}}
import { listenForUncaughtServerErrors } from "wasp/server/errors";

{=# onErrorFn.isDefined =}
{=& onErrorFn.importStatement =}
import { registerServerOnErrorFn } from "wasp/server/errors";
import type { ServerOnErrorFn } from "wasp/server";

// We register the function here, so it also receives the errors thrown while
// the rest of the server's code loads.
registerServerOnErrorFn({= onErrorFn.importIdentifier =} satisfies ServerOnErrorFn);

{=/ onErrorFn.isDefined =}
listenForUncaughtServerErrors({
  // In development, the server's process keeps running when the code changes.
  exitOnUncaughtException: import.meta.env.PROD,
});

export { reportFatalServerError } from "wasp/server/errors";
