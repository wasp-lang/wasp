import thisPackageJson from "#/package.json" with { type: "json" };
import * as fs from "node:fs/promises";
import { fileURLToPath, pathToFileURL } from "node:url";
import { debug } from "./debug.js";

/** Points to a `@wasp/cli` copy on disk. */
export interface WaspCliInstall {
  /** A real path, so symlinked installs of the same CLI compare equal. */
  runModulePath: string;
  version: string;
}

/** The `@wasp/cli` whose `bin.js` is executing right now. */
export async function getThisWaspCli(): Promise<WaspCliInstall> {
  return {
    runModulePath: await fs.realpath(
      fileURLToPath(import.meta.resolve("#/run-wasp-cli")),
    ),
    version: thisPackageJson.version,
  };
}

export function isSameWaspCli(
  waspCli: WaspCliInstall,
  otherWaspCli: WaspCliInstall,
): boolean {
  return waspCli.runModulePath === otherWaspCli.runModulePath;
}

type WaspCliRunModule = typeof import("./run-wasp-cli.js");

/** Runs the other Wasp CLI in this process. */
export async function handOverTo(waspCli: WaspCliInstall): Promise<number> {
  debug("Handing over to the Wasp CLI at %s", waspCli.runModulePath);
  // Windows paths like `C:\...` aren't valid import specifiers,
  // so import the file URL.
  const { runWaspCli }: WaspCliRunModule = await import(
    pathToFileURL(waspCli.runModulePath).href
  );
  return runWaspCli();
}
