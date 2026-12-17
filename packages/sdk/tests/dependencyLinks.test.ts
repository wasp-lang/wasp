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
      peerDependencies: { express: "^5.0.0", prisma: "6.0.0" },
    });
  });

  afterEach(() => {
    fs.rmSync(projectDir, { recursive: true, force: true });
  });

  const link = () => linkWaspDependencies({ waspPackageDir, generatedAppDir });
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
    writePackage(storeDirOf("server", "@wasp/auth"), { name: "@wasp/auth" });
    writePackage(storeDirOf("server", "express"), { name: "express" });

    link();

    expect(resolveLink("@wasp/auth")).toBe(storeDirOf("server", "@wasp/auth"));
    expect(resolveLink("express")).toBe(storeDirOf("server", "express"));
  });

  it("links the packages of a Wasp package that a required peer dependency brings", () => {
    writePackage(storeDirOf("server", "@wasp/auth"), {
      name: "@wasp/auth",
      dependencies: { oslo: "^1.0.0" },
    });
    writePackage(storeDirOf("server", "oslo"), { name: "oslo" });

    link();

    expect(resolveLink("oslo")).toBe(storeDirOf("server", "oslo"));
  });

  it("doesn't link the packages of another package that a required peer dependency brings", () => {
    writePackage(storeDirOf("server", "express"), {
      name: "express",
      dependencies: { qs: "^6.0.0" },
    });
    writePackage(storeDirOf("server", "qs"), { name: "qs" });

    link();

    expect(linkNames()).not.toContain("qs");
  });

  it("prefers the package of a required peer dependency over the one its Wasp package brings", () => {
    writePackage(storeDirOf("server", "@wasp/auth"), {
      name: "@wasp/auth",
      dependencies: { express: "^4.0.0" },
    });
    writePackage(storeDirOf("server", "express"), { name: "express" });
    writePackage(
      path.join(storeDirOf("server", "@wasp/auth"), "node_modules/express"),
      { name: "express" },
    );

    link();

    expect(resolveLink("express")).toBe(storeDirOf("server", "express"));
  });

  it("doesn't link the other packages of the Wasp package", () => {
    link();

    expect(linkNames()).toEqual(["@wasp"]);
    expect(
      fs.readdirSync(path.join(generatedAppDir, "node_modules/@wasp")),
    ).toEqual(["server"]);
  });

  it("fails when a required peer dependency of the Wasp package is missing", () => {
    fs.rmSync(storeDirOf("wasp", "@wasp/server"));

    expect(link).toThrow("@wasp/server");
  });

  it("skips a package that isn't installed", () => {
    link();

    expect(linkNames()).not.toContain("express");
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
    writePackage(storeDirOf("server", "express"), { name: "express" });
    link();
    fs.rmSync(storeDirOf("server", "express"), { recursive: true });

    link();

    expect(linkNames()).not.toContain("express");
  });

  it("leaves an up-to-date link alone", () => {
    link();
    const linkPath = path.join(generatedAppDir, "node_modules/@wasp/server");
    const createdAt = fs.lstatSync(linkPath).birthtimeMs;

    link();

    expect(fs.lstatSync(linkPath).birthtimeMs).toBe(createdAt);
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
