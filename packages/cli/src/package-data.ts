// `scripts/make-cli-npm-packages` and `mise-tasks/build/dev-packages.ts`
// run this file with Node's type stripping, so it's best to keep the
// imports to types and Node.js built-ins.

import { report as processReport } from "node:process";

// The format of `data.json`, which lists the sub-packages that hold the Wasp
// binary (one per platform), and the API each sub-package exports.

export interface CliSubPackageInfo {
  packageName: string;
}

export interface CliPackageData {
  subPackages: {
    [os: string]: {
      [arch: string]: {
        // `UNDEFINED_LIBC_NAME` where libc doesn't apply.
        [libc: string]: CliSubPackageInfo;
      };
    };
  };
}

export interface CliSubPackageAPI {
  waspBinPath: string;
  dataDirPath: string;
}

export interface PlatformTarget {
  os: string;
  cpu: string;
  libc: string;
}

// This can be any string representing a lack of a defined libc for the build
// (e.g. macOS or Windows don't use libc in the same way Linux does).
// The usual convention is to call it "unknown".
export const UNDEFINED_LIBC_NAME = "unknown" as const;

export function findSubPackageInfo(
  packageData: CliPackageData,
  { os, cpu, libc }: PlatformTarget,
): CliSubPackageInfo | undefined {
  return packageData.subPackages[os]?.[cpu]?.[libc];
}

export function getCurrentPlatformTarget(): PlatformTarget {
  const { platform: os, arch: cpu } = process;
  const libc =
    os === "linux" ? (isGlibc() ? "glibc" : "musl") : UNDEFINED_LIBC_NAME;
  return { os, cpu, libc };
}

// Adapted from rollup:
// https://github.com/rollup/rollup/blob/c5f3e1d3162ccb36e18704138c21457a084ef358/native.js#L5-L11.
function isGlibc(): boolean {
  try {
    const header = (
      processReport.getReport() as { header?: { glibcVersionRuntime?: string } }
    ).header;
    return Boolean(header?.glibcVersionRuntime);
  } catch {
    return false;
  }
}
