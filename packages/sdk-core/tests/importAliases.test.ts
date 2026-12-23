import * as fs from "node:fs";
import * as os from "node:os";
import * as path from "node:path";
import { afterEach, beforeEach, describe, expect, it } from "vitest";
import { importAliases } from "../src/node/sdk/importAliases";

describe("importAliases", () => {
  let projectDir: string;

  beforeEach(() => {
    projectDir = fs.mkdtempSync(path.join(os.tmpdir(), "wasp-import-aliases-"));
  });

  afterEach(() => {
    fs.rmSync(projectDir, { recursive: true, force: true });
  });

  const writeFile = (pathInProject: string, content: unknown) => {
    const filePath = path.join(projectDir, pathInProject);
    fs.mkdirSync(path.dirname(filePath), { recursive: true });
    fs.writeFileSync(filePath, JSON.stringify(content));
  };

  // Stands in for the bundler, which only finds files that exist.
  const resolveImport = async (
    importSpecifier: string,
    importer = path.join(projectDir, "src/index.ts"),
  ) => {
    const plugin = importAliases(path.join(projectDir, "tsconfig.src.json"));
    const pluginContext = {
      resolve: async (candidatePath: string) =>
        fs.existsSync(candidatePath) ? { id: candidatePath } : null,
    };
    const resolvedImport = await plugin.resolveId.call(
      pluginContext,
      importSpecifier,
      importer,
      {},
    );
    return resolvedImport === null
      ? null
      : path.relative(projectDir, resolvedImport.id);
  };

  describe("with the tsconfig that comes with @wasp/wasp", () => {
    beforeEach(() => {
      const waspPackageDir = path.join(projectDir, "node_modules/@wasp/wasp");
      fs.mkdirSync(waspPackageDir, { recursive: true });
      fs.copyFileSync(
        path.join(import.meta.dirname, "../../wasp/tsconfig.paths.json"),
        path.join(waspPackageDir, "tsconfig.paths.json"),
      );
      writeFile("tsconfig.src.json", {
        extends: "@wasp/wasp/tsconfig.paths.json",
      });
      writeFile(".wasp/out/sdk/wasp/dist/client/operations", {});
    });

    it("resolves a `wasp/*` import to the generated SDK", async () => {
      expect(await resolveImport("wasp/client/operations")).toBe(
        ".wasp/out/sdk/wasp/dist/client/operations",
      );
    });

    it("leaves an import alone when the SDK doesn't have the file", async () => {
      expect(await resolveImport("wasp/client/missing")).toBeNull();
    });

    it("leaves other packages alone", async () => {
      expect(await resolveImport("react")).toBeNull();
      expect(await resolveImport("@wasp/sdk-core")).toBeNull();
    });
  });

  it("resolves the Prisma client the way the generated SDK does", async () => {
    writeFile("tsconfig.src.json", {});
    const importers: (string | undefined)[] = [];
    const plugin = importAliases(path.join(projectDir, "tsconfig.src.json"));

    await plugin.resolveId.call(
      {
        resolve: async (source: string, importer: string | undefined) => {
          importers.push(importer);
          return { id: source };
        },
      },
      "@prisma/client",
      path.join(projectDir, "src/index.ts"),
      {},
    );

    expect(importers).toEqual([
      path.join(projectDir, ".wasp/out/sdk/wasp/package.json"),
    ]);
  });

  describe("with the project's own `paths`", () => {
    beforeEach(() => {
      writeFile("tsconfig.src.json", {
        compilerOptions: {
          paths: {
            "@/*": ["./src/*"],
            "wasp/*": ["./.wasp/out/sdk/wasp/dist/*"],
          },
        },
      });
      writeFile("src/components/Button", {});
      writeFile(".wasp/out/sdk/wasp/dist/auth/user", {});
    });

    it("resolves the project's alias", async () => {
      expect(await resolveImport("@/components/Button")).toBe(
        "src/components/Button",
      );
    });

    it("still resolves a `wasp/*` import", async () => {
      expect(await resolveImport("wasp/auth/user")).toBe(
        ".wasp/out/sdk/wasp/dist/auth/user",
      );
    });

    it("leaves the imports of an installed package alone", async () => {
      const importerInPackage = path.join(
        projectDir,
        "node_modules/some-package/index.js",
      );
      expect(
        await resolveImport("@/components/Button", importerInPackage),
      ).toBeNull();
    });
  });
});
