import packageJson from "#/package.json" with { type: "json" };
import * as fs from "node:fs";
import * as path from "node:path";
import { fileURLToPath } from "node:url";
import satisfies from "semver/functions/satisfies.js";
import minVersion from "semver/ranges/min-version.js";
import { CLIError } from "./cli-error.js";
import { debug } from "./debug.js";
import {
  findSubPackageInfo,
  getCurrentPlatformTarget,
  UNDEFINED_LIBC_NAME,
  type CliPackageData,
  type CliSubPackageAPI,
  type PlatformTarget,
} from "./package-data.js";
import { loadRepoDevSubPackage } from "./repo-dev-sub-package.js";

export async function loadSubPackageForCurrentPlatform(): Promise<CliSubPackageAPI> {
  const packageData = await readPackageData();
  if (packageData === undefined) {
    debug("No CLI package data, so this is the Wasp repo's own @wasp/cli.");
    return loadRepoDevSubPackage(
      path.dirname(fileURLToPath(import.meta.resolve("#/package.json"))),
    );
  }

  const currentPlatform = getCurrentPlatformTarget();

  const subPackageInfo = findSubPackageInfo(packageData, currentPlatform);
  if (!subPackageInfo) {
    throw new CLIError(
      `Wasp is not supported on this platform (${formatPlatform(currentPlatform)}). ` +
        `Supported platforms: ${listSupportedPlatforms(packageData).join(", ")}.`,
    );
  }
  debug("Selected sub-package: %j", subPackageInfo);

  try {
    const subPackageModule: { default: CliSubPackageAPI } = await import(
      subPackageInfo.packageName
    );
    return subPackageModule.default;
  } catch (error: unknown) {
    // A common case for failure here is that the Node.js version is not
    // supported. `npm` doesn't like to complain when being specifically asked
    // to install a package, but will then **not** install our subpackages
    // because they are marked as "optionalDependencies". Because it is quite
    // a common case, we'll check if we're on an unsupported Node version and
    // throw a specific error for that.
    assertNodeVersionIsSupported(
      process.versions.node,
      packageJson.engines.node,
    );
    throw new CLIError(
      "Can't locate the correct executable for your platform. Try installing the project's packages again.",
      { cause: error },
    );
  }
}

// Only the published package and the dev tarball have `data.json`.
async function readPackageData(): Promise<CliPackageData | undefined> {
  const packageDataImport = "#/data.json";
  if (!fs.existsSync(fileURLToPath(import.meta.resolve(packageDataImport)))) {
    return undefined;
  }
  // TypeScript must see a `string` instead of the path, since the file
  // doesn't exist at dev time.
  const { default: packageData } = await import(packageDataImport as string, {
    with: { type: "json" },
  });
  return packageData as CliPackageData;
}

function listSupportedPlatforms(packageData: CliPackageData): string[] {
  return Object.entries(packageData.subPackages).flatMap(([os, cpus]) =>
    Object.entries(cpus).flatMap(([cpu, libcs]) =>
      Object.keys(libcs).map((libc) => formatPlatform({ os, cpu, libc })),
    ),
  );
}

// E.g. `linux-arm64-musl`, or `darwin-arm64` where libc doesn't apply.
function formatPlatform({ os, cpu, libc }: PlatformTarget): string {
  return [os, cpu, ...(libc === UNDEFINED_LIBC_NAME ? [] : [libc])].join("-");
}

function assertNodeVersionIsSupported(
  nodeVersion: string,
  requiredNodeVersionRange: string,
): void {
  if (!satisfies(nodeVersion, requiredNodeVersionRange)) {
    throw new CLIError(
      `Your Node.js version (${nodeVersion}) is not supported. Please upgrade to Node.js ${minVersion(requiredNodeVersionRange)} or later to use Wasp.`,
    );
  }
}
