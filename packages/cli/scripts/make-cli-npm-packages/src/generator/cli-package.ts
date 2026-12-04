import fs from "fs-extra";
import * as path from "node:path";
import type { PackageJson } from "type-fest";
import {
  CLI_PACKAGE_SOURCE_DIR,
  CLI_PACKAGE_STATIC_FILES,
  copyStaticFiles,
} from "../common.ts";
import type { TarballData } from "../schema/input-data.ts";
import {
  UNDEFINED_LIBC_NAME,
  type CliPackageData,
  type PlatformTarget,
} from "../schema/output-data.ts";

/** A platform package and the platform it holds the Wasp binary for. */
export interface CliSubPackage {
  packageName: string;
  target: PlatformTarget;
}

export function makeCliPackage({
  packageVersion,
  subPackages,
  outputDirPath,
}: {
  packageVersion: string;
  subPackages: { packageName: string; data: TarballData }[];
  outputDirPath: string;
}) {
  console.group("Creating CLI package...");

  console.log(`Preparing CLI package directory: ${outputDirPath}`);
  fs.emptyDirSync(outputDirPath);

  copyStaticFiles(
    CLI_PACKAGE_STATIC_FILES,
    CLI_PACKAGE_SOURCE_DIR,
    outputDirPath,
  );

  const packageJson = generatePackageJson(packageVersion, subPackages);
  const outPackageJsonPath = path.join(outputDirPath, "package.json");
  fs.writeJsonSync(outPackageJsonPath, packageJson);
  console.log(`Wrote package.json to: ${outPackageJsonPath}`);

  writeDataFile(subPackages, outputDirPath);

  console.log(`CLI package created at: ${outputDirPath}`);

  console.groupEnd();
}

function generatePackageJson(
  packageVersion: string,
  subPackages: { packageName: string; data: TarballData }[],
): PackageJson {
  console.group("Generating package.json...");

  const cliPackageJson = readCliPackageJsonForPublishing(packageVersion);

  cliPackageJson.optionalDependencies = {};
  for (const subPkgName of subPackages) {
    cliPackageJson.optionalDependencies[subPkgName.packageName] =
      packageVersion;
  }

  // `os` and `cpu` stay on the platform sub-packages, or npm would refuse to
  // install any Wasp project on other platforms.

  console.log("Filled out package.json fields");
  console.groupEnd();

  return cliPackageJson;
}

/**
 * `pnpm pack` resolves the `workspace:` and `catalog:` versions only inside of
 * the workspace, and we pack this package outside of it.
 */
export function readCliPackageJsonForPublishing(
  packageVersion?: string,
): PackageJson {
  const cliPackageJsonPath = path.join(CLI_PACKAGE_SOURCE_DIR, "package.json");
  const cliPackageJson = fs.readJsonSync(cliPackageJsonPath) as PackageJson;
  console.log(`Read package.json source: ${cliPackageJsonPath}`);

  cliPackageJson.version = packageVersion ?? cliPackageJson.version;

  // The other Wasp packages, which we publish at the same version.
  for (const [name, version] of Object.entries(
    cliPackageJson.dependencies ?? {},
  )) {
    if (version?.startsWith("workspace:")) {
      cliPackageJson.dependencies![name] = cliPackageJson.version;
    }
  }

  delete cliPackageJson.devDependencies;

  return cliPackageJson;
}

function writeDataFile(
  subPackages: { packageName: string; data: TarballData }[],
  outputDirPath: string,
) {
  console.group("Writing data file for CLI package...");

  const cliPackageData = makeCliPackageData(
    subPackages.map(({ packageName, data }) => {
      const { os, cpu, libc = UNDEFINED_LIBC_NAME } = data.target;
      return { packageName, target: { os, cpu, libc } };
    }),
  );

  fs.writeJsonSync(path.join(outputDirPath, "data.json"), cliPackageData);
  console.log("Wrote data.json");

  console.groupEnd();
}

export function makeCliPackageData(
  subPackages: CliSubPackage[],
): CliPackageData {
  const cliPackageData: CliPackageData = { subPackages: {} };
  for (const {
    packageName,
    target: { os, cpu, libc },
  } of subPackages) {
    cliPackageData.subPackages[os] ??= {};
    cliPackageData.subPackages[os][cpu] ??= {};
    cliPackageData.subPackages[os][cpu][libc] = { packageName };
  }
  return cliPackageData;
}
