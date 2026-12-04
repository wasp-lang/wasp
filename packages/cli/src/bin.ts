#!/usr/bin/env node

import { CLIError } from "./cli-error.js";
import { debug } from "./debug.js";
import { findProjectWaspCli } from "./find-project-wasp-cli.js";
import { runAsEntryPoint, runWaspCli } from "./run-wasp-cli.js";
import {
  getThisWaspCli,
  handOverTo,
  isSameWaspCli,
} from "./wasp-cli-install.js";

/*
Every Wasp project installs `@wasp/wasp`, which depends on `@wasp/cli`,
which brings the Wasp binary for the platform.
So the project's Wasp version is the project's `@wasp/wasp` version.

Users can also install `@wasp/cli` globally, to e.g. `wasp start` instead of
`npm run dev`, and to run `wasp new` before any project exists.
Because that global CLI can be a different version than the project's local
`@wasp/cli` version, we always want to delegate to it inside of a project.

So, a `@wasp/cli` started from this file (usually the global one) will always
first look for the Wasp project it runs in (`find-project-wasp-cli.ts`).
It will try to find the Wasp project root, and its local `@wasp/cli` through Node.
If there is no project, or it is the local one itself, it continues.
If the local one is another `@wasp/cli`, it hands over to it (`wasp-cli-install.ts`).

The local `@wasp/cli` usually doesn't start from this file.
The project's scripts run the `wasp` executable of the local `@wasp/wasp`,
which imports its own `@wasp/cli` as a regular dependency.

Whichever `@wasp/cli` ends up running, it will call `runWaspCli` (`run-wasp-cli.ts`),
which runs the Wasp binary and tells it which `@wasp/cli` version started it.

The Wasp binary will then check on its own that it is the project's Wasp version.
See `waspc/cli/src/Wasp/Cli/Command/Require/WaspNpmPackageAvailable.hs`.
*/
await runAsEntryPoint(main);

async function main(): Promise<number> {
  const thisWaspCli = await getThisWaspCli();
  const projectWaspCli = await findProjectWaspCli(process.cwd());

  if (projectWaspCli === undefined) {
    debug("No project Wasp CLI found, running this one.");
    return runWaspCli();
  }
  if (isSameWaspCli(projectWaspCli, thisWaspCli)) {
    debug("Running as the project's own Wasp CLI.");
    return runWaspCli();
  }

  debug(
    "Started by Wasp CLI %s, handing over to the project's Wasp CLI %s.",
    thisWaspCli.version,
    projectWaspCli.version,
  );
  return handOverTo(projectWaspCli).catch(
    CLIError.rethrowWith("Failed to run the project's Wasp CLI."),
  );
}
