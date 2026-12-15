#!/usr/bin/env node
//MISE description="Packs the unreleased @wasp/wasp and the packages it depends on into waspc/.dev-packages/, for Wasp projects to depend on the Wasp in this repo."
/// <reference types="node" />
// TODO(#2262): Once Wasp works with pnpm, the repo's Wasp apps join the pnpm
// workspace and depend on `@wasp/wasp` through `workspace:*`, so they stop
// needing the tarballs. What stays is for projects outside the workspace
// (`wasp new` with the dev CLI).
//
// The unreleased Wasp isn't on npm, so the repo's Wasp apps depend on tarballs
// of it instead (see `Wasp.Cli.DevWaspNpmPackages`). The tarballs get copied
// into a project's root dir, and they depend on each other by their paths
// there, so a project only has to depend on the `@wasp/wasp` tarball.
//
// The dev `@wasp/cli` runs the `wasp-cli` binary built in this repo, whose
// path is written into its tarball.

import {
  mkdirSync,
  mkdtempSync,
  readFileSync,
  renameSync,
  rmSync,
  writeFileSync,
} from "node:fs";
import { tmpdir } from "node:os";
import { basename, dirname, join, relative } from "node:path";
import {
  CLI_PACKAGE_SOURCE_DIR,
  CLI_PACKAGE_STATIC_FILES,
  copyStaticFiles,
} from "../../packages/cli/scripts/make-cli-npm-packages/src/common.ts";
import {
  makeCliPackageData,
  readCliPackageJsonForPublishing,
} from "../../packages/cli/scripts/make-cli-npm-packages/src/generator/cli-package.ts";
import { getCurrentPlatformTarget } from "../../packages/cli/scripts/make-cli-npm-packages/src/schema/output-data.ts";
import type { CliSubPackageAPI } from "../../packages/cli/src/package-data.ts";
import {
  getPackageDirPath,
  getPackageName,
  WASP_PACKAGE_DIR_NAMES,
} from "../../waspc/tools/packages/utils.ts";
import {
  assertPackageVersionMatchesWaspc,
  getPackageJson,
  getRepoRootPath,
  getWaspcDirPath,
  runCmd,
  runCmdAndGetStdout,
} from "../../waspc/tools/utils.ts";

const DEV_PACKAGES_DIR_NAME = ".dev-packages";
// Keep in sync with `devWaspNpmPackagesManifestFile` in
// `Wasp.Cli.DevWaspNpmPackages` and `waspc/tools/reinstallDevWaspAppDeps.ts`.
const DEV_PACKAGES_MANIFEST_FILE_NAME = "dev-packages.json";
const DEV_CLI_SUB_PACKAGE_FILE_NAME = "dev-sub-package.js";

// We pack `@wasp/cli` ourselves, with the dev CLI sub-package.
const CLI_PACKAGE_DIR_NAME = "cli";

const DEPENDENCY_FIELDS = [
  "dependencies",
  "peerDependencies",
  "optionalDependencies",
] as const;

try {
  buildDevPackages();
} catch (e) {
  console.error(`ERROR: ${e instanceof Error ? e.message : String(e)}`);
  process.exitCode = 1;
}

function buildDevPackages(): void {
  const devPackagesDir = join(getWaspcDirPath(), DEV_PACKAGES_DIR_NAME);
  rmSync(devPackagesDir, { recursive: true, force: true });
  mkdirSync(devPackagesDir, { recursive: true });

  const devCliSubPackage = getDevCliSubPackage();
  const packedDir = mkdtempSync(join(tmpdir(), "wasp-dev-packages-"));
  try {
    const tarballs: TarballFileNames = {};
    for (const packageDirName of WASP_PACKAGE_DIR_NAMES) {
      const packageName = getPackageName(packageDirName);
      console.log(`Building ${packageName}`);
      runCmd(
        "pnpm",
        [
          "--filter",
          packageName,
          "--fail-if-no-match",
          "run",
          // Some packages only list dependencies, and have nothing to build.
          "--if-present",
          "build",
        ],
        { cwd: getRepoRootPath() },
      );
      const packedTarballPath =
        packageDirName === CLI_PACKAGE_DIR_NAME
          ? packDevCliPackage(packedDir, devPackagesDir, devCliSubPackage)
          : packPackage(getPackageDirPath(packageDirName), packedDir);
      tarballs[packageName] = makeDevTarballFileName(packageDirName);
      packTarballPointingAtItsSiblings(
        packedTarballPath,
        join(devPackagesDir, tarballs[packageName]),
      );
    }

    writeFileSync(
      join(devPackagesDir, DEV_PACKAGES_MANIFEST_FILE_NAME),
      JSON.stringify({ tarballs }, null, 2) + "\n",
    );
  } finally {
    rmSync(packedDir, { recursive: true, force: true });
  }

  console.log(`Dev packages are in ${devPackagesDir}`);
}

/** The tarball's file name of each package, by the package's name. */
type TarballFileNames = Record<string, string>;

/**
 * The tarballs get copied into a project's root dir, next to its
 * package.json, so the names are hidden files that say what they are. They
 * don't have the version, so a version bump doesn't change the project's
 * package.json.
 *
 * Keep in sync with `devTarballFilePattern` in `Wasp.Project.WaspNpmPackage`
 * and the root `.gitignore`.
 */
function makeDevTarballFileName(packageDirName: string): string {
  return `.wasp-dev-${packageDirName}.tgz`;
}

/**
 * A packed package names the other Wasp packages by their version, which isn't
 * on npm, so our tarballs name each other's files instead. A project that
 * depends on one tarball then gets the rest without overrides.
 *
 * npm reads a relative path inside a tarball as relative to that tarball's
 * dir, which is the project's dir.
 */
function packTarballPointingAtItsSiblings(
  packedTarballPath: string,
  devTarballPath: string,
): void {
  const tmpDir = mkdtempSync(join(tmpdir(), "wasp-dev-package-"));
  try {
    // A relative archive path, since tar reads the `C:` of a Windows path as a
    // remote host.
    runCmd("tar", ["-xzf", relative(tmpDir, packedTarballPath)], {
      cwd: tmpDir,
    });
    // npm tarballs keep the package in a `package` dir.
    const packageDir = join(tmpDir, "package");
    const packageJsonPath = join(packageDir, "package.json");
    const packageJson = JSON.parse(readFileSync(packageJsonPath, "utf8"));
    for (const dependencyField of DEPENDENCY_FIELDS) {
      for (const dependencyName of Object.keys(
        packageJson[dependencyField] ?? {},
      )) {
        const dependencyDirName = WASP_PACKAGE_DIR_NAMES.find(
          (packageDirName) => getPackageName(packageDirName) === dependencyName,
        );
        if (dependencyDirName) {
          packageJson[dependencyField][dependencyName] =
            `file:./${makeDevTarballFileName(dependencyDirName)}`;
        }
      }
    }
    writeFileSync(packageJsonPath, JSON.stringify(packageJson, null, 2) + "\n");
    // `pnpm pack` gives the same bytes for the same files, so a rebuild
    // without changes keeps the integrity hashes in the projects' lockfiles.
    // Packed next to its destination, since renaming fails across drives.
    renameSync(
      packPackage(packageDir, dirname(devTarballPath)),
      devTarballPath,
    );
  } finally {
    rmSync(tmpDir, { recursive: true, force: true });
  }
}

/** Returns the tarball's path. */
function packPackage(packageDir: string, destinationDir: string): string {
  const { name, version } = getPackageJson(packageDir);
  assertPackageVersionMatchesWaspc(name, version);
  console.log(`Packing ${name}`);
  const packOutput: { filename: string } = JSON.parse(
    runCmdAndGetStdout(
      "pnpm",
      ["pack", "--json", "--pack-destination", destinationDir],
      { cwd: packageDir },
    ),
  );
  return join(destinationDir, basename(packOutput.filename));
}

/** The Wasp binary built in this repo, and its data dir. */
function getDevCliSubPackage(): CliSubPackageAPI {
  const waspBinPath = process.env.WASP_DEV_CLI_BIN ?? getCabalWaspCliBinPath();
  const dataDirPath =
    process.env.WASP_DEV_DATA_DIR ?? join(getWaspcDirPath(), "data");
  console.log(`Dev @wasp/cli runs ${waspBinPath} with data dir ${dataDirPath}`);
  return { waspBinPath, dataDirPath };
}

function getCabalWaspCliBinPath(): string {
  return runCmdAndGetStdout("cabal", ["list-bin", "wasp-cli"], {
    cwd: getWaspcDirPath(),
  }).trim();
}

/** Returns the tarball's path. */
function packDevCliPackage(
  destinationDir: string,
  devPackagesDir: string,
  devCliSubPackage: CliSubPackageAPI,
): string {
  const tmpDir = mkdtempSync(join(tmpdir(), "wasp-dev-cli-"));
  try {
    // The published package (see `packages/cli/scripts/make-cli-npm-packages`),
    // with the dev CLI sub-package next to the compiled CLI in place of the
    // platform packages.
    copyStaticFiles(CLI_PACKAGE_STATIC_FILES, CLI_PACKAGE_SOURCE_DIR, tmpDir);
    writeFileSync(
      join(tmpDir, "dist", DEV_CLI_SUB_PACKAGE_FILE_NAME),
      makeDevCliSubPackageModule(devPackagesDir, devCliSubPackage),
    );

    writeFileSync(
      join(tmpDir, "package.json"),
      JSON.stringify(readCliPackageJsonForPublishing(), null, 2) + "\n",
    );

    // Only this machine's platform. `dist/load-sub-package.js` imports `packageName`, a
    // path relative to it.
    const data = makeCliPackageData([
      {
        packageName: `./${DEV_CLI_SUB_PACKAGE_FILE_NAME}`,
        target: getCurrentPlatformTarget(),
      },
    ]);
    writeFileSync(join(tmpDir, "data.json"), JSON.stringify(data));

    return packPackage(tmpDir, destinationDir);
  } finally {
    rmSync(tmpDir, { recursive: true, force: true });
  }
}

/**
 * The dev stand-in for the platform packages of `@wasp/cli`. `@wasp/cli`
 * passes its environment on to the Wasp binary, which uses the dev packages
 * only with the variable set (see `Wasp.Cli.DevWaspNpmPackages`).
 *
 * The paths are of this checkout, so the tarball differs between machines,
 * and `reinstall-dev-wasp-app-deps` always drops its lockfile entry.
 */
function makeDevCliSubPackageModule(
  devPackagesDir: string,
  devCliSubPackage: CliSubPackageAPI,
): string {
  return [
    `process.env.WASP_DEV_PACKAGES_DIR ??= ${JSON.stringify(devPackagesDir)};`,
    `export default ${JSON.stringify(devCliSubPackage, null, 2)};`,
    "",
  ].join("\n");
}
