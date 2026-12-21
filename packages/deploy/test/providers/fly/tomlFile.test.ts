import { describe, expect, test } from "vitest";
import {
  addTopLevelLineToToml,
  inferBasename,
} from "../../../src/providers/fly/tomlFile.js";

describe("inferBasename", () => {
  test("strips the suffix", () => {
    expect(inferBasename("my-app-server")).toBe("my-app");
  });

  test("only strips the trailing suffix when base name also contains it", () => {
    expect(inferBasename("my-server-app-server")).toBe("my-server-app");
  });

  test("returns unchanged if no suffix present", () => {
    expect(inferBasename("my-app")).toBe("my-app");
  });
});

describe("addTopLevelLineToToml", () => {
  test("adds the line before the first table", () => {
    expect(addTopLevelLineToToml("a = 1\n\n[b]\n  c = 2\n", "d = 3")).toBe(
      "a = 1\nd = 3\n\n[b]\n  c = 2\n",
    );
  });

  test("adds the line at the end if there are no tables", () => {
    expect(addTopLevelLineToToml("a = 1\n", "d = 3")).toBe("a = 1\nd = 3\n");
  });
});
