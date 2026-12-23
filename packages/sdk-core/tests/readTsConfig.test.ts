import * as fs from "node:fs";
import * as os from "node:os";
import * as path from "node:path";
import { afterEach, beforeEach, describe, expect, it } from "vitest";
import { readTsConfig } from "../src/node/sdk/readTsConfig";

describe("readTsConfig", () => {
  let projectDir: string;

  beforeEach(() => {
    projectDir = fs.realpathSync(
      fs.mkdtempSync(path.join(os.tmpdir(), "wasp-read-tsconfig-")),
    );
    const waspPackageDir = path.join(projectDir, "node_modules/@wasp/wasp");
    fs.mkdirSync(waspPackageDir, { recursive: true });
    fs.copyFileSync(
      path.join(import.meta.dirname, "../../wasp/tsconfig.paths.json"),
      path.join(waspPackageDir, "tsconfig.paths.json"),
    );
  });

  afterEach(() => {
    fs.rmSync(projectDir, { recursive: true, force: true });
  });

  const writeTsConfig = (pathInProject: string, config: unknown) => {
    const filePath = path.join(projectDir, pathInProject);
    fs.mkdirSync(path.dirname(filePath), { recursive: true });
    fs.writeFileSync(filePath, JSON.stringify(config));
  };
  const read = () =>
    readTsConfig(path.join(projectDir, "tsconfig.src.json"), projectDir);

  it("gives the options that come from the extended tsconfigs", () => {
    writeTsConfig("config/base.json", {
      extends: "@wasp/wasp/tsconfig.paths.json",
      compilerOptions: { module: "esnext", outDir: "../.wasp/out/user" },
    });
    writeTsConfig("tsconfig.src.json", {
      extends: "./config/base.json",
      include: ["src"],
    });

    const config = read();

    expect(config.include).toEqual(["src"]);
    expect(config.compilerOptions?.module).toBe("esnext");
    expect(config.compilerOptions?.outDir).toBe(".wasp/out/user");
    expect(config.compilerOptions?.paths?.["wasp/*"]).toEqual([
      ".wasp/out/sdk/wasp/dist/*",
    ]);
    expect(config.compilerOptions?.paths?.["wasp/spec"]).toEqual([
      "node_modules/@wasp/wasp/lib/spec.d.ts",
    ]);
  });

  it("gives only the last `paths`, which replace the earlier ones", () => {
    writeTsConfig("tsconfig.src.json", {
      extends: "@wasp/wasp/tsconfig.paths.json",
      compilerOptions: { paths: { "@/*": ["./src/*"] } },
    });

    expect(read().compilerOptions?.paths).toEqual({ "@/*": ["src/*"] });
  });

  it("reads a tsconfig without compiler options", () => {
    writeTsConfig("tsconfig.src.json", { files: [], references: [] });

    expect(read().files).toEqual([]);
  });

  it("throws when an extended tsconfig doesn't exist", () => {
    writeTsConfig("tsconfig.src.json", { extends: "./missing.json" });

    expect(read).toThrow("missing.json");
  });
});
