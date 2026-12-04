// The dev stand-in for the platform packages of `@wasp/cli`, for the dev
// `@wasp/cli` tarball. The `@wasp/cli` of the repo's pnpm workspace has its
// own, `packages/cli/src/repo-dev-sub-package.ts`.
//
// `mise-tasks/build/dev-packages.ts` strips the types and puts the result into the
// dev `@wasp/cli`, so this file can only import types and Node.js built-ins.

import { existsSync, readFileSync } from "node:fs";
import { dirname, join, resolve } from "node:path";
import type { CliSubPackageAPI } from "../../packages/cli/src/package-data.ts";

// Keep in sync with `DEV_PACKAGES_MANIFEST_FILE_NAME` in `mise-tasks/build/dev-packages.ts`.
const DEV_PACKAGES_MANIFEST_FILE_NAME = "dev-packages.json";

const devPackagesDir = findDevPackagesDir();

// `@wasp/cli` passes its environment on to the Wasp binary, which uses the dev
// packages only with this variable set (see `Wasp.Cli.DevWaspNpmPackages`).
process.env.WASP_DEV_PACKAGES_DIR ??= devPackagesDir;

const { waspBinPath, dataDirPath }: CliSubPackageAPI = JSON.parse(
  readFileSync(join(devPackagesDir, DEV_PACKAGES_MANIFEST_FILE_NAME), "utf8"),
);

export default { waspBinPath, dataDirPath } satisfies CliSubPackageAPI;

/**
 * Reads it from the `@wasp/cli` override, which names the dev `@wasp/cli`
 * tarball whether `@wasp/wasp` is a regular or a dev dependency.
 */
function findDevPackagesDir(): string {
  let dir = import.meta.dirname;
  while (true) {
    const specifier = readWaspCliOverride(dir);
    if (specifier?.startsWith("file:")) {
      return dirname(resolve(dir, specifier.slice("file:".length)));
    }
    const parentDir = dirname(dir);
    if (parentDir === dir) {
      throw new Error(
        "This is a development build of @wasp/cli, but no package.json or pnpm-workspace.yaml above it overrides @wasp/cli with the dev tarball.",
      );
    }
    dir = parentDir;
  }
}

/**
 * npm and Bun keep the overrides in `package.json`, pnpm in
 * `pnpm-workspace.yaml`. Keep in sync with `pointProjectAtDevWaspNpmPackages`
 * in `Wasp.Cli.DevWaspNpmPackages`, which writes them.
 */
function readWaspCliOverride(dir: string): string | undefined {
  const packageJsonPath = join(dir, "package.json");
  if (existsSync(packageJsonPath)) {
    const packageJson: { overrides?: Record<string, unknown> } = JSON.parse(
      readFileSync(packageJsonPath, "utf8"),
    );
    const specifier = packageJson.overrides?.["@wasp/cli"];
    if (typeof specifier === "string") {
      return specifier;
    }
  }

  const pnpmWorkspaceFilePath = join(dir, "pnpm-workspace.yaml");
  if (existsSync(pnpmWorkspaceFilePath)) {
    // This file can only use Node.js built-ins, so it has no YAML parser.
    return readFileSync(pnpmWorkspaceFilePath, "utf8").match(
      /^\s+["']?@wasp\/cli["']?:\s*["']?([^"'\s]+)/m,
    )?.[1];
  }

  return undefined;
}
