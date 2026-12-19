import { spawn } from "node:child_process";
import type { Plugin } from "vite";

interface TypeScriptCheckOptions {
  srcTsConfigPath: string;
}

export function typescriptCheck(options: TypeScriptCheckOptions): Plugin {
  let rootDir!: string;

  return {
    name: "wasp:typescript-check",
    apply: "build",
    configResolved(config) {
      rootDir = config.root;
    },
    async buildStart() {
      await runTsc(rootDir, options.srcTsConfigPath);
    },
  };
}

function runTsc(rootDir: string, srcTsConfigPath: string): Promise<void> {
  return new Promise((resolve, reject) => {
    const child = spawn("tsc", ["--project", srcTsConfigPath, "--noEmit"], {
      cwd: rootDir,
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
