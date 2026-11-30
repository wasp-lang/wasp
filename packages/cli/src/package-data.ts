// `scripts/make-cli-npm-packages` and `mise-tasks/build/dev-packages.ts`
// run this file with Node's type stripping, so it's best to keep the
// imports to types and Node.js built-ins.

// TODO: See if we can eventually move the runtime into `wasp-cli-package-data-types` too.
//       We would need to either bundle `@wasp/cli` or publish `wasp-cli-package-data-types`.

import { report as processReport } from "node:process";
import type {
  CliPackageData,
  CliSubPackageInfo,
  PlatformTarget,
} from "wasp-cli-package-data-types";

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
