import { createRequire } from "node:module";
import path from "node:path";
import { WaspProjectDir } from "./brandedTypes.js";
import { waspSays } from "./terminal.js";
import {
  getClientBuildArtefactsDir,
  getClientBuildDir,
} from "./waspProject.js";
import { createCommandWithCwd } from "./zx.js";

const serverUrlEnvVarName = "REACT_APP_API_URL";

export async function buildClient(
  serverUrl: string,
  { waspProjectDir }: { waspProjectDir: WaspProjectDir },
): Promise<string> {
  waspSays("Building web client for production...");

  const clientBuildDir = getClientBuildDir(waspProjectDir);
  const nodeCli = createCommandWithCwd("node", clientBuildDir);

  await nodeCli([findViteExecutable(clientBuildDir), "build"], {
    env: {
      ...process.env,
      [serverUrlEnvVarName]: serverUrl,
    },
  });

  return getClientBuildArtefactsDir(waspProjectDir);
}

/**
 * Finds Vite the way Node does from the project. Its `.bin` link isn't in the
 * project's own `node_modules` when the project is in a workspace that hoists
 * its packages.
 */
function findViteExecutable(projectDir: string): string {
  const requireFromProject = createRequire(
    path.join(projectDir, "package.json"),
  );
  const vitePackageJsonPath = requireFromProject.resolve("vite/package.json");
  const vitePackageJson: { bin: { vite: string } } =
    requireFromProject(vitePackageJsonPath);
  return path.join(path.dirname(vitePackageJsonPath), vitePackageJson.bin.vite);
}
