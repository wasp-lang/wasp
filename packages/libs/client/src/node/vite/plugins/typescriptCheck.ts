import { spawn } from "node:child_process";
import type { Plugin } from "vite";

/**
 * Type-checks the generated server when building the app. Through its project
 * reference, `tsc --build` also checks all of the user's source files.
 */
export function typescriptCheck({
  serverRootDir,
}: {
  serverRootDir: string;
}): Plugin {
  let rootDir!: string;
  let typeCheck: Promise<void> | undefined;

  return {
    name: "wasp:typescript-check",
    apply: "build",
    sharedDuringBuild: true,
    configResolved(config) {
      rootDir = config.root;
    },
    async buildStart() {
      // Vite calls this for each environment, but they share the source code.
      typeCheck ??= runTsc(rootDir, serverRootDir);
      await typeCheck;
    },
  };
}

function runTsc(cwd: string, projectDir: string): Promise<void> {
  return new Promise((resolve, reject) => {
    const child = spawn("tsc", ["--build", projectDir], {
      cwd,
      stdio: "inherit",
      shell: process.platform === "win32",
    });

    child.once("error", reject);
    child.once("close", (code) =>
      code === 0
        ? resolve()
        : reject(new Error(`TypeScript check failed (exit ${code})`)),
    );
  });
}
