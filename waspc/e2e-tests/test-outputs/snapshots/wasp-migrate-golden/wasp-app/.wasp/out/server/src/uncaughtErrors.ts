import { listenForUncaughtServerErrors } from "wasp/server/errors";

listenForUncaughtServerErrors({
  // In development, the server's process keeps running when the code changes.
  exitOnUncaughtException: import.meta.env.PROD,
});

export { reportFatalServerError } from "wasp/server/errors";
