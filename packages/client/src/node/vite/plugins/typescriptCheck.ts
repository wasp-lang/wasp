import { spawn } from "node:child_process";
import { createRequire } from "node:module";
import * as path from "node:path";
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
    const child = spawn(
      process.execPath,
      [findTscFile(), "--project", srcTsConfigPath, "--noEmit"],
      { cwd: rootDir, stdio: "inherit" },
    );

    child.once("error", reject);
    child.once("close", (code) =>
      code === 0
        ? resolve()
        : reject(new Error(`TypeScript check failed (exit ${code})`)),
    );
  });
}

/** `tsc` is only in the `PATH` when a package manager runs Vite. */
function findTscFile(): string {
  const require = createRequire(import.meta.url);
  const packageJsonPath = require.resolve("typescript/package.json");
  const packageJson: { bin: { tsc: string } } = require(packageJsonPath);
  return path.join(path.dirname(packageJsonPath), packageJson.bin.tsc);
}
