import { existsSync } from "node:fs";
import * as fs from "node:fs/promises";
import { createRequire } from "node:module";
import * as path from "node:path";
import { CLIError } from "./cli-error.js";
import { debug } from "./debug.js";
import type { WaspCliInstall } from "./wasp-cli-install.js";

const WASP_PACKAGE_NAME = "@wasp/wasp";
const WASP_CLI_PACKAGE_NAME = "@wasp/cli";

/**
 * Finds the CLI that the Wasp project's `@wasp/wasp` pins
 * with Node's resolution algorithm.
 */
export async function findProjectWaspCli(
  startDir: string,
): Promise<WaspCliInstall | undefined> {
  const waspProjectDir = findWaspProjectDir(startDir);
  if (waspProjectDir === undefined) {
    return undefined;
  }

  const waspPackageJsonPath = resolveWaspNpmPackageJsonPath(waspProjectDir);
  if (waspPackageJsonPath === undefined) {
    debug(
      "No %s installed for the project in %s",
      WASP_PACKAGE_NAME,
      waspProjectDir,
    );
    return undefined;
  }

  const waspCli = await findWaspCliFromWaspPackageJson(waspPackageJsonPath);
  debug("Found the project's Wasp CLI at %s", waspCli.runModulePath);
  return waspCli;
}

/**
 * Searches for a dir with a `.wasproot` file.
 * Keep in sync with `findWaspProjectDir` in `waspc/cli/src/Wasp/Cli/Command/Require/InWaspProject.hs`.
 */
function findWaspProjectDir(startDir: string): string | undefined {
  let dir = startDir;
  while (true) {
    if (existsSync(path.join(dir, ".wasproot"))) {
      return dir;
    }
    const parentDir = path.dirname(dir);
    const isRootDir = parentDir === dir;
    if (isRootDir) {
      return undefined;
    }
    dir = parentDir;
  }
}

/**
 * Keep in sync with `resolveWaspNpmPackageJsonPath` in `waspc/src/Wasp/Project/WaspNpmPackage.hs`.
 */
function resolveWaspNpmPackageJsonPath(
  waspProjectDir: string,
): string | undefined {
  // Without the trailing separator, Node resolves from the parent dir.
  const requireFromProject = createRequire(waspProjectDir + path.sep);
  return tryResolving(requireFromProject, `${WASP_PACKAGE_NAME}/package.json`);
}

async function findWaspCliFromWaspPackageJson(
  waspPackageJsonPath: string,
): Promise<WaspCliInstall> {
  // Resolve `@wasp/cli` from where `@wasp/wasp` really is (due to symlinks).
  const requireFromWasp = createRequire(await fs.realpath(waspPackageJsonPath));

  const waspCliPackageJsonPath = tryResolving(
    requireFromWasp,
    `${WASP_CLI_PACKAGE_NAME}/package.json`,
  );
  if (waspCliPackageJsonPath === undefined) {
    throw new CLIError(
      `Missing \`${WASP_CLI_PACKAGE_NAME}\`. Install the project's packages again.`,
    );
  }

  const { version }: { version: string } = requireFromWasp(
    waspCliPackageJsonPath,
  );

  return {
    runModulePath: await fs.realpath(
      requireFromWasp.resolve(`${WASP_CLI_PACKAGE_NAME}/internal/run-wasp-cli`),
    ),
    version,
  };
}

function tryResolving(
  require: NodeJS.Require,
  request: string,
): string | undefined {
  try {
    return require.resolve(request);
  } catch (error: unknown) {
    if (isModuleNotFoundError(error)) {
      return undefined;
    }
    throw error;
  }
}

function isModuleNotFoundError(error: unknown): boolean {
  return (
    error instanceof Error &&
    "code" in error &&
    error.code === "MODULE_NOT_FOUND"
  );
}
