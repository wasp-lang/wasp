#!/usr/bin/env node
//MISE description="Packs the unreleased @wasp/wasp and the packages it depends on into waspc/.dev-packages/, for Wasp projects to depend on the Wasp in this repo."
/// <reference types="node" />
// The unreleased Wasp isn't on npm. The repo's Wasp apps get it through the
// pnpm workspace. Projects outside of the workspace, which `wasp new` creates
// with the dev CLI, depend on tarballs of it instead, and so do the Docker
// builds of both (see `Wasp.Cli.DevWaspNpmPackages`).
//
// The tarballs depend on each other by their absolute paths, so a project only
// has to depend on the `@wasp/wasp` tarball.
//
// The dev `@wasp/cli` runs the `wasp-cli` binary built in this repo. The one
// in a tarball has its path written into it, and the one in the workspace
// reads it from the manifest this task writes (see
// `packages/cli/src/repo-dev-sub-package.ts`).

import {
  mkdirSync,
  mkdtempSync,
  readFileSync,
  rmSync,
  writeFileSync,
} from "node:fs";
import { tmpdir } from "node:os";
import { basename, join } from "node:path";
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
  buildWaspPackages,
  getPackageDirPath,
  WASP_NPM_SUBPACKAGE_NAMES,
  WASP_PACKAGE_NAMES,
} from "../../waspc/tools/packages/utils.ts";
import {
  assertPackageVersionMatchesWaspc,
  getPackageJson,
  getWaspcDirPath,
  runCmd,
  runCmdAndGetStdout,
} from "../../waspc/tools/utils.ts";

const DEV_PACKAGES_DIR_NAME = ".dev-packages";
// Keep in sync with `packages/cli/src/repo-dev-sub-package.ts` and
// `devWaspNpmPackagesManifestFile` in `Wasp.Cli.DevWaspNpmPackages`.
const DEV_PACKAGES_MANIFEST_FILE_NAME = "dev-packages.json";
const DEV_CLI_SUB_PACKAGE_FILE_NAME = "dev-sub-package.js";
const DEPENDENCY_FIELDS = [
  "dependencies",
  "peerDependencies",
  "optionalDependencies",
] as const;

// We pack `@wasp/cli` ourselves, with the dev CLI sub-package.
const CLI_PACKAGE_NAME = "@wasp/cli";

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

  console.log("Building packages");
  buildWaspPackages(WASP_NPM_SUBPACKAGE_NAMES);

  const devCliSubPackage = getDevCliSubPackage();
  const tarballs: TarballFileNames = {};
  for (const packageName of WASP_PACKAGE_NAMES) {
    tarballs[packageName] =
      packageName === CLI_PACKAGE_NAME
        ? packDevCliPackage(devPackagesDir, devCliSubPackage)
        : packPackage(getPackageDirPath(packageName), devPackagesDir);
  }
  pointTarballsAtEachOther(devPackagesDir, tarballs);

  writeFileSync(
    join(devPackagesDir, DEV_PACKAGES_MANIFEST_FILE_NAME),
    JSON.stringify({ ...devCliSubPackage, tarballs }, null, 2) + "\n",
  );

  console.log(`Dev packages are in ${devPackagesDir}`);
}

/** The tarball's file name of each package, by the package's name. */
type TarballFileNames = Record<string, string>;

/**
 * A packed package names the other Wasp packages by their version, which isn't
 * on npm. We repack each tarball so that it names their tarballs instead. A
 * project that depends on one tarball then gets the rest without overrides.
 */
function pointTarballsAtEachOther(
  devPackagesDir: string,
  tarballs: TarballFileNames,
): void {
  for (const tarball of Object.values(tarballs)) {
    const tmpDir = mkdtempSync(join(tmpdir(), "wasp-dev-package-"));
    try {
      runCmd("tar", ["-xzf", join(devPackagesDir, tarball), "-C", tmpDir]);
      // npm tarballs keep the package in a `package` dir.
      const packageDir = join(tmpDir, "package");
      const packageJsonPath = join(packageDir, "package.json");
      const packageJson = JSON.parse(readFileSync(packageJsonPath, "utf8"));
      for (const dependencyField of DEPENDENCY_FIELDS) {
        for (const dependencyName of Object.keys(
          packageJson[dependencyField] ?? {},
        )) {
          if (dependencyName in tarballs) {
            packageJson[dependencyField][dependencyName] = makeFileSpecifier(
              join(devPackagesDir, tarballs[dependencyName]),
            );
          }
        }
      }
      writeFileSync(
        packageJsonPath,
        JSON.stringify(packageJson, null, 2) + "\n",
      );
      // `pnpm pack` gives the same bytes for the same files, so a rebuild
      // without changes keeps the integrity hashes in the projects' lockfiles.
      packPackage(packageDir, devPackagesDir);
    } finally {
      rmSync(tmpDir, { recursive: true, force: true });
    }
  }
}

/** npm wants forward slashes, also on Windows. */
function makeFileSpecifier(filePath: string): string {
  return `file:${filePath.replaceAll("\\", "/")}`;
}

/** Returns the tarball's file name. */
function packPackage(packageDir: string, destinationDir: string): string {
  const { name, version } = getPackageJson(packageDir);
  // The repo's Wasp apps name the tarballs at the Wasp version in their package.json.
  assertPackageVersionMatchesWaspc(name, version);
  console.log(`Packing ${name}`);
  const packOutput: { filename: string } = JSON.parse(
    runCmdAndGetStdout(
      "pnpm",
      ["pack", "--json", "--pack-destination", destinationDir],
      { cwd: packageDir },
    ),
  );
  return basename(packOutput.filename);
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

/** Returns the tarball's file name. */
function packDevCliPackage(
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

    return packPackage(tmpDir, devPackagesDir);
  } finally {
    rmSync(tmpDir, { recursive: true, force: true });
  }
}

/**
 * The dev stand-in for the platform packages of `@wasp/cli`. `@wasp/cli`
 * passes its environment on to the Wasp binary, which uses the dev packages
 * only with the variable set (see `Wasp.Cli.DevWaspNpmPackages`).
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
