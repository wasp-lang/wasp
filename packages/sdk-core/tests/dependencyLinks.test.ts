import * as fs from "node:fs";
import * as os from "node:os";
import * as path from "node:path";
import { afterEach, beforeEach, describe, expect, it } from "vitest";
import {
  getImportedPackageName,
  isWaspDependencyImport,
  linkWaspDependencies,
} from "../src/node/sdk/dependencyLinks";

describe("linkWaspDependencies", () => {
  let projectDir: string;
  let generatedAppDir: string;
  let waspPackageDir: string;

  beforeEach(() => {
    // macOS's temp dir is a symlink, and the links point at real paths.
    projectDir = fs.realpathSync(
      fs.mkdtempSync(path.join(os.tmpdir(), "wasp-dependency-links-")),
    );
    generatedAppDir = path.join(projectDir, ".wasp/out");
    // Like pnpm, which keeps each package next to its own dependencies, apart
    // from the project's `node_modules`.
    waspPackageDir = storeDirOf("wasp", "@wasp/wasp");
    writePackage(waspPackageDir, {
      name: "@wasp/wasp",
      dependencies: { "@wasp/cli": "1.0.0" },
      peerDependencies: { "@wasp/server": "1.0.0", lucia: "^3.0.0" },
      peerDependenciesMeta: { lucia: { optional: true } },
    });
    writePackage(storeDirOf("wasp", "@wasp/cli"), { name: "@wasp/cli" });
    writePackage(storeDirOf("wasp", "lucia"), { name: "lucia" });
    linkInStore("wasp", "@wasp/server", serverPackageDir());
    writePackage(serverPackageDir(), {
      name: "@wasp/server",
      dependencies: { "@wasp/auth": "1.0.0" },
      peerDependencies: {
        arctic: "^1.0.0",
        express: "^5.0.0",
        prisma: "6.0.0",
      },
      peerDependenciesMeta: { arctic: { optional: true } },
    });
    for (const packageName of ["@wasp/auth", "express", "prisma"]) {
      writePackage(storeDirOf("server", packageName), { name: packageName });
    }
  });

  afterEach(() => {
    fs.rmSync(projectDir, { recursive: true, force: true });
  });

  const link = () =>
    linkWaspDependencies({ waspPackageDir, projectDir, generatedAppDir });
  const resolveLink = (linkPathInLinksDir: string) =>
    fs.realpathSync(
      path.join(generatedAppDir, "node_modules", linkPathInLinksDir),
    );
  const linkNames = () =>
    fs.readdirSync(path.join(generatedAppDir, "node_modules"));
  const storeDirOf = (storeEntryName: string, packageName: string) =>
    path.join(
      projectDir,
      "node_modules/.store",
      storeEntryName,
      "node_modules",
      packageName,
    );
  const serverPackageDir = () => storeDirOf("server", "@wasp/server");
  const linkInStore = (
    storeEntryName: string,
    packageName: string,
    targetDir: string,
  ) => {
    const linkPath = storeDirOf(storeEntryName, packageName);
    fs.mkdirSync(path.dirname(linkPath), { recursive: true });
    fs.symlinkSync(targetDir, linkPath);
  };

  it("links a required peer dependency of the Wasp package", () => {
    link();

    expect(resolveLink("@wasp/server")).toBe(serverPackageDir());
  });

  it("links the packages of a required peer dependency from next to it", () => {
    link();

    expect(resolveLink("@wasp/auth")).toBe(storeDirOf("server", "@wasp/auth"));
    expect(resolveLink("express")).toBe(storeDirOf("server", "express"));
  });

  it("doesn't link the other packages of the Wasp package", () => {
    link();

    expect(linkNames()).toEqual(["@wasp", "express", "prisma"]);
    expect(
      fs.readdirSync(path.join(generatedAppDir, "node_modules/@wasp")),
    ).toEqual(["auth", "server"]);
  });

  it("fails when a required peer dependency of the Wasp package is missing", () => {
    fs.rmSync(storeDirOf("wasp", "@wasp/server"));

    expect(link).toThrow("@wasp/server");
  });

  it.each(["@wasp/auth", "express"])(
    "fails when the required package %s is missing",
    (packageName) => {
      fs.rmSync(storeDirOf("server", packageName), { recursive: true });

      expect(link).toThrow(packageName);
    },
  );

  it("links an optional peer dependency only when it's installed", () => {
    link();
    expect(linkNames()).not.toContain("arctic");

    writePackage(storeDirOf("server", "arctic"), { name: "arctic" });
    link();
    expect(resolveLink("arctic")).toBe(storeDirOf("server", "arctic"));
  });

  it("links the executables of a package", () => {
    writePackage(storeDirOf("server", "prisma"), {
      name: "prisma",
      bin: { prisma: "build/index.js" },
    });

    link();

    expect(resolveLink(".bin/prisma")).toBe(
      path.join(storeDirOf("server", "prisma"), "build/index.js"),
    );
  });

  it("removes the link of a package that is gone", () => {
    writePackage(storeDirOf("server", "arctic"), { name: "arctic" });
    link();
    fs.rmSync(storeDirOf("server", "arctic"), { recursive: true });

    link();

    expect(linkNames()).not.toContain("arctic");
  });

  it("leaves an up-to-date link alone", () => {
    link();
    const linkPath = path.join(generatedAppDir, "node_modules/@wasp/server");
    const createdAt = fs.lstatSync(linkPath).birthtimeMs;

    link();

    expect(fs.lstatSync(linkPath).birthtimeMs).toBe(createdAt);
  });

  describe("with the Prisma client", () => {
    const prismaClientDir = () =>
      path.join(generatedAppDir, "node_modules/@prisma/client");
    const installPrismaClient = (packageDir: string, version = "6.0.0") => {
      writePackage(packageDir, { name: "@prisma/client", version });
      fs.writeFileSync(path.join(packageDir, "index.js"), version);
      fs.mkdirSync(path.join(packageDir, "runtime"), { recursive: true });
    };
    let dirOutsideProject: string;

    beforeEach(() => {
      dirOutsideProject = fs.realpathSync(
        fs.mkdtempSync(path.join(os.tmpdir(), "wasp-shared-store-")),
      );
      writePackage(serverPackageDir(), {
        name: "@wasp/server",
        peerDependencies: { "@prisma/client": "6.0.0" },
      });
    });

    afterEach(() => {
      fs.rmSync(dirOutsideProject, { recursive: true, force: true });
    });

    it("links it when it's installed in the project", () => {
      installPrismaClient(storeDirOf("server", "@prisma/client"));

      link();

      expect(fs.lstatSync(prismaClientDir()).isSymbolicLink()).toBe(true);
    });

    describe("installed outside of the project", () => {
      beforeEach(() => {
        installPrismaClient(dirOutsideProject);
        linkInStore("server", "@prisma/client", dirOutsideProject);
      });

      it("copies its files and links its folders", () => {
        link();

        expect(fs.realpathSync(path.join(prismaClientDir(), "index.js"))).toBe(
          path.join(prismaClientDir(), "index.js"),
        );
        expect(resolveLink("@prisma/client/runtime")).toBe(
          path.join(dirOutsideProject, "runtime"),
        );
      });

      it("keeps the generated client until the version changes", () => {
        link();
        const generatedClientDir = path.join(
          generatedAppDir,
          "node_modules/.prisma/client",
        );
        fs.mkdirSync(generatedClientDir, { recursive: true });

        link();
        expect(fs.existsSync(generatedClientDir)).toBe(true);

        installPrismaClient(dirOutsideProject, "6.1.0");
        link();
        expect(fs.existsSync(generatedClientDir)).toBe(false);
        expect(
          fs.readFileSync(path.join(prismaClientDir(), "index.js"), "utf-8"),
        ).toBe("6.1.0");
      });

      it("replaces an earlier link without touching the installed package", () => {
        fs.mkdirSync(path.dirname(prismaClientDir()), { recursive: true });
        fs.symlinkSync(dirOutsideProject, prismaClientDir());

        link();

        expect(fs.lstatSync(prismaClientDir()).isSymbolicLink()).toBe(false);
        expect(
          fs.lstatSync(path.join(dirOutsideProject, "runtime")).isDirectory(),
        ).toBe(true);
      });
    });
  });

  describe("isWaspDependencyImport", () => {
    beforeEach(() => {
      link();
    });

    it.each(["@wasp/server", "@wasp/server/node"])(
      "is true for %s, which is of a linked package",
      (importSpecifier) => {
        expect(isWaspDependencyImport(generatedAppDir, importSpecifier)).toBe(
          true,
        );
      },
    );

    it.each(["lodash", "@wasp/other", "./@wasp/server", "/@wasp/server"])(
      "is false for %s",
      (importSpecifier) => {
        expect(isWaspDependencyImport(generatedAppDir, importSpecifier)).toBe(
          false,
        );
      },
    );
  });
});

describe("getImportedPackageName", () => {
  it.each([
    ["zod", "zod"],
    ["zod/v4", "zod"],
    ["@wasp/auth", "@wasp/auth"],
    ["@wasp/auth/browser", "@wasp/auth"],
    ["@wasp", undefined],
    ["./zod", undefined],
    ["/abs/zod", undefined],
  ])("of %s is %s", (importSpecifier, packageName) => {
    expect(getImportedPackageName(importSpecifier)).toBe(packageName);
  });
});

function writePackage(
  packageDir: string,
  packageJson: Record<string, unknown>,
): void {
  fs.mkdirSync(packageDir, { recursive: true });
  fs.writeFileSync(
    path.join(packageDir, "package.json"),
    JSON.stringify(packageJson),
  );
  const { bin } = packageJson;
  if (typeof bin === "object" && bin !== null) {
    for (const binFile of Object.values(bin)) {
      const binFilePath = path.join(packageDir, binFile);
      fs.mkdirSync(path.dirname(binFilePath), { recursive: true });
      fs.writeFileSync(binFilePath, "");
    }
  }
}
