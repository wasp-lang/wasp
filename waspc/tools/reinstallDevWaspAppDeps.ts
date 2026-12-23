import { execa } from "execa";
import { copyFileSync, readFileSync } from "node:fs";
import { join } from "node:path";
import {
  getPackageName,
  WASP_MAIN_PACKAGE_DIR_NAME,
} from "./packages/utils.ts";
import { getPackageJson, getWaspcDirPath } from "./utils.ts";
import { removeStaleWaspLockEntries } from "./waspAppPackageLock.ts";

/**
 * TODO(#2262): Once the repo's Wasp apps join the pnpm workspace, `pnpm install`
 * at the repo root replaces this.
 *
 * The repo's Wasp apps depend on the dev Wasp npm packages through tarballs in
 * their own dir (see `mise-tasks/build/dev-packages.ts`), which we copy there.
 * Repacked tarballs make `npm install` fail with `EINTEGRITY` on their stale
 * lockfile entries, so we drop those first.
 */
export async function reinstallDevWaspAppDeps(
  waspAppDir: string,
): Promise<void> {
  if (dependsOnDevWaspNpmPackages(waspAppDir)) {
    copyDevTarballsInto(waspAppDir);
  }
  await removeStaleWaspLockEntries(waspAppDir);
  await execa({
    cwd: waspAppDir,
    stdio: "inherit",
    verbose: "short",
  })`npm install`;
}

function dependsOnDevWaspNpmPackages(waspAppDir: string): boolean {
  const waspMainPackageName = getPackageName(WASP_MAIN_PACKAGE_DIR_NAME);
  return Boolean(
    getPackageJson(waspAppDir).dependencies?.[waspMainPackageName]?.startsWith(
      "file:",
    ),
  );
}

function copyDevTarballsInto(waspAppDir: string): void {
  const devPackagesDir =
    process.env.WASP_DEV_PACKAGES_DIR ??
    join(getWaspcDirPath(), ".dev-packages");
  const { tarballs }: { tarballs: Record<string, string> } = JSON.parse(
    readFileSync(join(devPackagesDir, "dev-packages.json"), "utf8"),
  );
  for (const tarballFileName of Object.values(tarballs)) {
    copyFileSync(
      join(devPackagesDir, tarballFileName),
      join(waspAppDir, tarballFileName),
    );
  }
}
