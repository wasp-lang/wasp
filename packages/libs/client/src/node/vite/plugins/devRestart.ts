import { readFileSync } from "node:fs";
import * as path from "node:path";
import type { Plugin } from "vite";

/**
 * Restarts the dev server, and the process with the user's server, when Wasp
 * changes one of the files.
 */
export function devRestart(filePaths: string[]): Plugin {
  return {
    name: "wasp:dev-restart",
    apply: "serve",
    configureServer(server) {
      const contents = new Map(
        filePaths
          .map((filePath) => path.resolve(server.config.root, filePath))
          .map((filePath) => [filePath, readFileIfExists(filePath)]),
      );
      server.watcher.add([...contents.keys()]);

      const restartIfChanged = (changedPath: string) => {
        const filePath = path.resolve(changedPath);
        if (!contents.has(filePath)) {
          return;
        }
        const newContent = readFileIfExists(filePath);
        if (newContent === undefined) {
          // Wasp is updating what the file stands for (e.g. installing npm
          // packages). It writes the file again when it finishes.
          return;
        }
        // Wasp can write a file again with the same content.
        if (newContent !== contents.get(filePath)) {
          contents.set(filePath, newContent);
          void server.restart();
        }
      };
      server.watcher.on("add", restartIfChanged);
      server.watcher.on("change", restartIfChanged);
    },
  };
}

function readFileIfExists(filePath: string): string | undefined {
  try {
    return readFileSync(filePath, "utf-8");
  } catch {
    return undefined;
  }
}
