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
} from "../schema/output-data.ts";

export function makeCliPackage({
  packageName,
  packageVersion,
  subPackages,
  outputDirPath,
}: {
  packageName: string;
  packageVersion: string;
  subPackages: { packageName: string; data: TarballData }[];
  outputDirPath: string;
}) {
  console.group(`Creating CLI package ${packageName}...`);

  console.log(`Preparing CLI package directory: ${outputDirPath}`);
  fs.emptyDirSync(outputDirPath);

  copyStaticFiles(
    CLI_PACKAGE_STATIC_FILES,
    CLI_PACKAGE_SOURCE_DIR,
    outputDirPath,
  );

  const packageJson = generatePackageJson(
    packageName,
    packageVersion,
    subPackages,
  );
  const outPackageJsonPath = path.join(outputDirPath, "package.json");
  fs.writeJsonSync(outPackageJsonPath, packageJson);
  console.log(`Wrote package.json to: ${outPackageJsonPath}`);

  writeDataFile(subPackages, outputDirPath);

  console.log(`CLI package created at: ${outputDirPath}`);

  console.groupEnd();
}

function generatePackageJson(
  packageName: string,
  packageVersion: string,
  subPackages: { packageName: string; data: TarballData }[],
): PackageJson {
  console.group("Generating package.json...");

  const cliPackageJsonPath = path.join(CLI_PACKAGE_SOURCE_DIR, "package.json");
  const cliPackageJson = fs.readJsonSync(cliPackageJsonPath) as PackageJson;
  console.log(`Read package.json source: ${cliPackageJsonPath}`);

  cliPackageJson.name = packageName;
  cliPackageJson.version = packageVersion;
  // Only needed to build the package from source.
  delete cliPackageJson.scripts;
  delete cliPackageJson.devDependencies;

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

function writeDataFile(
  subPackages: { packageName: string; data: TarballData }[],
  outputDirPath: string,
) {
  console.group("Writing data file for CLI package...");

  const pkgPaths = { subPackages: {} } as CliPackageData;
  for (const subPackage of subPackages) {
    const { os, cpu, libc = UNDEFINED_LIBC_NAME } = subPackage.data.target;
    pkgPaths.subPackages[os] ??= {};
    pkgPaths.subPackages[os][cpu] ??= {};
    pkgPaths.subPackages[os][cpu][libc] = {
      packageName: subPackage.packageName,
    };
  }

  fs.writeJsonSync(path.join(outputDirPath, "data.json"), pkgPaths);
  console.log("Wrote data.json");

  console.groupEnd();
}
