import fs from "fs";
import path from "node:path";

import * as z from "zod";

import { WaspCliExe, WaspProjectDir } from "./brandedTypes.js";
import { assertDirExists, assertDirPathIsAbsolute } from "./validation.js";
import { createCommandWithCwd, tryRunJsonCommand } from "./zx.js";

const waspSpecSchema = z.object({
  decls: z.array(
    z.object({
      declType: z.string(),
      declValue: z.unknown(),
    }),
  ),
});

const appDeclValueSchema = z.object({
  client: z
    .object({
      baseDir: z.string().nullish(),
    })
    .nullish(),
});

type WaspSpec = z.infer<typeof waspSpecSchema>;

// `wasp show spec` analyzes the project, so run it once per project per CLI
// invocation and share the result between validation and the commands.
const waspSpecCache = new Map<string, Promise<WaspSpec | null>>();

export async function assertValidWaspProject(
  waspProjectDir: WaspProjectDir,
  waspExe: WaspCliExe,
): Promise<void> {
  const spec = await getWaspSpec(waspProjectDir, waspExe);
  if (spec === null) {
    throw new Error(
      [
        "The supplied Wasp directory does not appear to be a valid Wasp project.",
        "Please double check your Wasp project directory.",
      ].join("\n"),
    );
  }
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

export async function getClientBaseDir(
  waspProjectDir: WaspProjectDir,
  waspExe: WaspCliExe,
): Promise<string | undefined> {
  const spec = await getWaspSpec(waspProjectDir, waspExe);
  return spec === null ? undefined : extractClientBaseDir(spec);
}

export function extractClientBaseDir(spec: WaspSpec): string | undefined {
  const appDecl = spec.decls.find((decl) => decl.declType === "App");
  if (appDecl === undefined) {
    return undefined;
  }
  const { client } = appDeclValueSchema.parse(appDecl.declValue);
  return client?.baseDir ?? undefined;
}

/**
 * The server builds client links (password reset, email verification, OAuth
 * redirects) by appending routes to `WASP_WEB_CLIENT_URL`, so the URL has to
 * include the client's base dir when one is configured.
 */
export function getWebClientUrl(
  clientUrl: string,
  clientBaseDir: string | undefined,
): string {
  const baseDir = clientBaseDir?.replace(/\/+$/, "");
  if (!baseDir) {
    return clientUrl;
  }
  const normalizedBaseDir = baseDir.startsWith("/") ? baseDir : `/${baseDir}`;
  return `${clientUrl.replace(/\/+$/, "")}${normalizedBaseDir}`;
}

function getWaspSpec(
  waspProjectDir: WaspProjectDir,
  waspExe: WaspCliExe,
): Promise<WaspSpec | null> {
  const cacheKey = `${waspExe}\n${waspProjectDir}`;
  const cachedSpec = waspSpecCache.get(cacheKey);
  if (cachedSpec !== undefined) {
    return cachedSpec;
  }
  const waspCli = createCommandWithCwd(waspExe, waspProjectDir);
  const spec = tryRunJsonCommand(
    waspCli,
    ["show", "spec", "--json"],
    waspSpecSchema,
  );
  waspSpecCache.set(cacheKey, spec);
  return spec;
}
