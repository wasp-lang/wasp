import fs from "node:fs";
import os from "node:os";
import path from "node:path";
import { vi } from "vitest";

export type FakeClis = {
  waspProjectDir: string;
  waspExe: string;
  getCalls: () => string[][];
};

/**
 * Puts an executable that only records its calls on the `PATH` for each of the
 * given CLIs, so tests can run whole commands without deploying anything.
 *
 * @param scripts For each CLI, the body of a function that gets `args` and
 * returns what to print.
 */
export function setupFakeClis(
  scripts: Record<string, string>,
  { clientBaseDir }: { clientBaseDir?: string } = {},
): FakeClis {
  const dir = fs.realpathSync(
    fs.mkdtempSync(path.join(os.tmpdir(), "wasp-deploy-test-")),
  );
  const waspProjectDir = path.join(dir, "app");
  const binDir = path.join(dir, "bin");
  const callsFile = path.join(dir, "calls");
  fs.mkdirSync(waspProjectDir);
  fs.mkdirSync(binDir);
  fs.writeFileSync(callsFile, "");

  const spec = {
    decls: [
      { declType: "App", declValue: { client: { baseDir: clientBaseDir } } },
    ],
  };
  const allScripts = {
    wasp: `
      if (args[0] === "build") {
        fs.mkdirSync(".wasp/out", { recursive: true });
      }
      if (args[0] === "show") return ${JSON.stringify(JSON.stringify(spec))};
    `,
    ...scripts,
  };
  for (const [name, script] of Object.entries(allScripts)) {
    fs.writeFileSync(
      path.join(binDir, name),
      `#!${process.execPath}
const fs = require("node:fs");
const args = process.argv.slice(2);
fs.appendFileSync(${JSON.stringify(callsFile)}, JSON.stringify([${JSON.stringify(name)}, ...args]) + "\\n");
const output = ((args) => {${script}})(args);
if (output !== undefined) console.log(output);
`,
      { mode: 0o755 },
    );
  }
  vi.stubEnv("PATH", `${binDir}${path.delimiter}${process.env.PATH}`);

  return {
    waspProjectDir,
    waspExe: path.join(binDir, "wasp"),
    getCalls: () =>
      fs
        .readFileSync(callsFile, "utf8")
        .split("\n")
        .filter(Boolean)
        .map((line) => JSON.parse(line)),
  };
}
