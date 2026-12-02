import { describe, expect, it } from "vitest";
import { resolveSdkImport } from "../src/node/sdk/sdkExports";

describe("resolveSdkImport", () => {
  const sdkDir = "/project/.wasp/out/sdk/wasp";
  const sdkExports = {
    "./client/operations": "./client/operations/index.ts",
    "./client/api": "./api/index.ts",
    "./server/crud/*": "./server/crud/*.ts",
  };
  const resolve = (importSpecifier: string) =>
    resolveSdkImport(sdkDir, sdkExports, importSpecifier);

  it("resolves an export to the file it points at", () => {
    expect(resolve("wasp/client/operations")).toBe(
      `${sdkDir}/client/operations/index.ts`,
    );
    expect(resolve("wasp/client/api")).toBe(`${sdkDir}/api/index.ts`);
  });

  it("fills in the wildcard of an export", () => {
    expect(resolve("wasp/server/crud/tasks")).toBe(
      `${sdkDir}/server/crud/tasks.ts`,
    );
    expect(resolve("wasp/server/crud/")).toBeUndefined();
  });

  it("doesn't resolve what the SDK doesn't export", () => {
    expect(resolve("wasp/client/operations/internal")).toBeUndefined();
    expect(resolve("wasp/client/operations/index.ts")).toBeUndefined();
    expect(resolve("wasp")).toBeUndefined();
  });

  it("doesn't resolve imports of other packages", () => {
    expect(resolve("react")).toBeUndefined();
    expect(resolve("wasp-config/client/operations")).toBeUndefined();
    expect(resolve("./client/operations")).toBeUndefined();
  });
});
