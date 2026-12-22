import fs from "node:fs";
import os from "node:os";
import path from "node:path";
import { describe, expect, test } from "vitest";
import {
  addTopLevelLineToToml,
  getAppUrlBuildArgFromToml,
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

describe("getAppUrlBuildArgFromToml", () => {
  function getFromToml(content: string): string | undefined {
    const dir = fs.mkdtempSync(path.join(os.tmpdir(), "wasp-fly-toml-"));
    const tomlFilePath = path.join(dir, "fly-app.toml");
    fs.writeFileSync(tomlFilePath, content);
    try {
      return getAppUrlBuildArgFromToml(tomlFilePath, "WASP_WEB_CLIENT_URL");
    } finally {
      fs.rmSync(dir, { recursive: true });
    }
  }

  test("reads the build argument", () => {
    expect(
      getFromToml(
        "app = 'my-app'\n\n[build.args]\n  WASP_WEB_CLIENT_URL = 'https://myapp.com'\n",
      ),
    ).toBe("https://myapp.com");
  });

  test("returns undefined without build arguments", () => {
    expect(getFromToml("app = 'my-app'\n\n[build]\n")).toBeUndefined();
    expect(getFromToml("app = 'my-app'\n")).toBeUndefined();
  });
});
