import fs from "fs";
import path from "node:path";

import { WaspCliExe, WaspProjectDir } from "./brandedTypes.js";
import { assertDirExists, assertDirPathIsAbsolute } from "./validation.js";
import { createCommandWithCwd } from "./zx.js";

function runWaspShowSpec(waspProjectDir: WaspProjectDir, waspExe: WaspCliExe) {
  const waspCli = createCommandWithCwd(waspExe, waspProjectDir);
  return waspCli(["show", "spec", "--json"], {
    quiet: true,
    nothrow: true,
  });
}

export async function assertValidWaspProject(
  waspProjectDir: WaspProjectDir,
  waspExe: WaspCliExe,
): Promise<void> {
  const result = await runWaspShowSpec(waspProjectDir, waspExe);
  if (result.exitCode !== 0) {
    throw new Error(
      [
        "The supplied Wasp directory does not appear to be a valid Wasp project.",
        "Please double check your Wasp project directory.",
      ].join("\n"),
    );
  }
}

export function appendBaseDir(
  url: string,
  baseDir: string | undefined,
): string {
  if (baseDir === undefined || baseDir === "/") {
    return url;
  }
  const normalized = baseDir.replace(/\/+$/, "");
  if (normalized === "") {
    return url;
  }
  return `${url}${normalized}`;
}

export function clientBaseDirFromSpec(spec: unknown): string | undefined {
  if (typeof spec !== "object" || spec === null || !("decls" in spec)) {
    return undefined;
  }
  const { decls } = spec;
  if (!Array.isArray(decls)) {
    return undefined;
  }
  for (const decl of decls) {
    if (
      typeof decl !== "object" ||
      decl === null ||
      !("declType" in decl) ||
      decl.declType !== "App"
    ) {
      continue;
    }
    if (!("declValue" in decl)) {
      return undefined;
    }
    return readClientBaseDir(decl.declValue);
  }
  return undefined;
}

function readClientBaseDir(declValue: unknown): string | undefined {
  if (
    typeof declValue !== "object" ||
    declValue === null ||
    !("client" in declValue)
  ) {
    return undefined;
  }
  const { client } = declValue;
  if (typeof client !== "object" || client === null || !("baseDir" in client)) {
    return undefined;
  }
  const { baseDir } = client;
  if (typeof baseDir !== "string" || baseDir.length === 0) {
    return undefined;
  }
  return baseDir;
}

export async function getClientBaseDir(
  waspProjectDir: WaspProjectDir,
  waspExe: WaspCliExe,
): Promise<string | undefined> {
  const result = await runWaspShowSpec(waspProjectDir, waspExe);
  if (result.exitCode !== 0) {
    throw new Error(
      [
        "Could not read the Wasp project spec to determine client.baseDir.",
        "Please double check your Wasp project directory.",
      ].join("\n"),
    );
  }
  return clientBaseDirFromSpec(JSON.parse(result.stdout));
}

export function assertWaspProjectDirIsAbsoluteAndPresent(
  waspProjectDir: WaspProjectDir,
): void {
  const dirNameInError = "Wasp project directory";
  assertDirPathIsAbsolute(waspProjectDir, dirNameInError);
  assertDirExists(waspProjectDir, dirNameInError);
}

export function buildDirExists(waspProjectDir: WaspProjectDir): boolean {
  return fs.existsSync(getWaspBuildDir(waspProjectDir));
}

export function getServerBuildArtefactsDir(
  waspProjectDir: WaspProjectDir,
): string {
  return getServerDeploymentDir(waspProjectDir);
}

export function getClientBuildArtefactsDir(
  waspProjectDir: WaspProjectDir,
): string {
  return path.join(getClientDeploymentDir(waspProjectDir), "build");
}

function getWaspBuildDir(waspProjectDir: WaspProjectDir): string {
  return path.join(waspProjectDir, ".wasp", "out");
}

export function getServerDeploymentDir(waspProjectDir: WaspProjectDir): string {
  // The server is built from the Wasp out directory.
  return path.join(getWaspBuildDir(waspProjectDir), ".");
}

// Deployment tooling needs a dir outside of the user project dir where it can
// create files like a Dockerfile for the static server.
export function ensureClientDeploymentDir(
  waspProjectDir: WaspProjectDir,
): string {
  const clientDeploymentDir = getClientDeploymentDir(waspProjectDir);
  fs.mkdirSync(clientDeploymentDir, { recursive: true });
  return clientDeploymentDir;
}

function getClientDeploymentDir(waspProjectDir: WaspProjectDir): string {
  // The client is deployed from the `.out/web-app` dir.
  return path.join(getWaspBuildDir(waspProjectDir), "web-app");
}

export function getClientBuildDir(waspProjectDir: WaspProjectDir): string {
  // The client is built from the project root dir.
  return path.join(waspProjectDir, ".");
}
