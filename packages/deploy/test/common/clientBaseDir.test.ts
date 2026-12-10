import { describe, expect, test } from "vitest";
import {
  appendBaseDir,
  clientBaseDirFromSpec,
} from "../../src/common/waspProject.js";

describe("appendBaseDir", () => {
  test("appends a base directory to the client origin", () => {
    expect(appendBaseDir("https://a.fly.dev", "/my-app")).toBe(
      "https://a.fly.dev/my-app",
    );
  });

  test("drops a trailing slash on the base directory", () => {
    expect(appendBaseDir("https://a.fly.dev", "/my-app/")).toBe(
      "https://a.fly.dev/my-app",
    );
  });

  test("leaves the origin unchanged for the root base directory", () => {
    expect(appendBaseDir("https://a.fly.dev", "/")).toBe("https://a.fly.dev");
  });

  test("leaves the origin unchanged when baseDir is unset", () => {
    expect(appendBaseDir("https://a.fly.dev", undefined)).toBe(
      "https://a.fly.dev",
    );
  });

  test("keeps a Railway domain reference and adds the base directory", () => {
    const clientUrl = 'https://${{"client".RAILWAY_PUBLIC_DOMAIN}}';
    expect(appendBaseDir(clientUrl, "/my-app")).toBe(`${clientUrl}/my-app`);
  });
});

describe("clientBaseDirFromSpec", () => {
  test("reads client.baseDir from the App declaration", () => {
    const spec = {
      decls: [
        {
          declType: "Page",
          declValue: { component: {} },
        },
        {
          declType: "App",
          declValue: {
            title: "My App",
            client: { baseDir: "/my-app" },
          },
        },
      ],
    };

    expect(clientBaseDirFromSpec(spec)).toBe("/my-app");
  });

  test("returns undefined when the App has no client.baseDir", () => {
    const spec = {
      decls: [
        {
          declType: "App",
          declValue: {
            title: "My App",
            client: {},
          },
        },
      ],
    };

    expect(clientBaseDirFromSpec(spec)).toBeUndefined();
  });

  test("returns undefined when client.baseDir is null", () => {
    const spec = {
      decls: [
        {
          declType: "App",
          declValue: {
            client: { baseDir: null },
          },
        },
      ],
    };

    expect(clientBaseDirFromSpec(spec)).toBeUndefined();
  });
});
