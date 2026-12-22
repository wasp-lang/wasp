import path from "node:path";
import * as z from "zod";

import { WaspCliExe, WaspProjectDir } from "./brandedTypes.js";
import { assertDirExists, assertDirPathIsAbsolute } from "./validation.js";
import { createCommandWithCwd, runJsonCommand } from "./zx.js";

export async function assertValidWaspProject(
  waspProjectDir: WaspProjectDir,
  waspExe: WaspCliExe,
): Promise<void> {
  const waspCli = createCommandWithCwd(waspExe, waspProjectDir);
  const result = await waspCli(["show", "spec", "--json"], {
    quiet: true,
    nothrow: true,
  });
  if (result.exitCode !== 0) {
    throw new Error(
      [
        "The supplied Wasp directory does not appear to be a valid Wasp project.",
        "Please double check your Wasp project directory.",
      ].join("\n"),
    );
  }
}

export function assertWaspProjectDirIsAbsoluteAndPresent(
  waspProjectDir: WaspProjectDir,
): void {
  const dirNameInError = "Wasp project directory";
  assertDirPathIsAbsolute(waspProjectDir, dirNameInError);
  assertDirExists(waspProjectDir, dirNameInError);
}

const WaspSpecSchema = z.object({
  decls: z.array(
    z.object({
      declType: z.string(),
      declValue: z.unknown(),
    }),
  ),
});

const AppDeclValueSchema = z.object({
  client: z.object({ baseDir: z.string().nullish() }).nullish(),
});

/**
 * Returns the value of `client.baseDir`, the path the whole app is under.
 */
export async function getClientBaseDir({
  waspProjectDir,
  waspExe,
}: {
  waspProjectDir: WaspProjectDir;
  waspExe: WaspCliExe;
}): Promise<string> {
  const waspCli = createCommandWithCwd(waspExe, waspProjectDir);
  const { decls } = await runJsonCommand(
    waspCli,
    ["show", "spec", "--json"],
    WaspSpecSchema,
  );
  const appDecl = decls.find(({ declType }) => declType === "App");
  if (appDecl === undefined) {
    throw new Error("Couldn't find the app in the output of `wasp show spec`.");
  }
  return AppDeclValueSchema.parse(appDecl.declValue).client?.baseDir ?? "/";
}

/**
 * The directory with the generated `Dockerfile` and everything it needs.
 */
export function getDeploymentDir(waspProjectDir: WaspProjectDir): string {
  return path.join(waspProjectDir, ".wasp", "out");
}
