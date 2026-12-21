import { describe, expect, test } from "vitest";
import type { RailwayProjectName } from "../../../src/providers/railway/brandedTypes.js";
import {
  createRailwayDbServiceName,
  createRailwayServerServiceName,
} from "../../../src/providers/railway/railwayService/nameGenerator.js";

describe("createRailwayServerServiceName", () => {
  test("appends -server suffix", () => {
    const name = createRailwayServerServiceName("my-app" as RailwayProjectName);
    expect(name).toBe("my-app-server");
  });
});

describe("createRailwayDbServiceName", () => {
  test("always returns Postgres", () => {
    expect(createRailwayDbServiceName()).toBe("Postgres");
  });
});
