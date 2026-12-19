import { describe, expect, test } from "vitest";
import {
  extractClientBaseDir,
  getWebClientUrl,
} from "../../src/common/waspProject.js";

function appSpecWithClient(client: unknown) {
  return {
    decls: [
      {
        declType: "App",
        declValue: { name: "myApp", client },
      },
    ],
  };
}

describe("extractClientBaseDir", () => {
  test("returns the client base dir from the app spec", () => {
    expect(
      extractClientBaseDir(appSpecWithClient({ baseDir: "/my-app" })),
    ).toBe("/my-app");
  });

  test("returns undefined when the client has no base dir", () => {
    expect(
      extractClientBaseDir(appSpecWithClient({ baseDir: null })),
    ).toBeUndefined();
    expect(extractClientBaseDir(appSpecWithClient(null))).toBeUndefined();
  });

  test("returns undefined when there is no app declaration", () => {
    expect(extractClientBaseDir({ decls: [] })).toBeUndefined();
  });
});

describe("getWebClientUrl", () => {
  test("appends the base dir to the client url", () => {
    expect(getWebClientUrl("https://my-client.fly.dev", "/my-app")).toBe(
      "https://my-client.fly.dev/my-app",
    );
  });

  test("keeps the client url when there is no base dir", () => {
    expect(getWebClientUrl("https://my-client.fly.dev", undefined)).toBe(
      "https://my-client.fly.dev",
    );
    expect(getWebClientUrl("https://my-client.fly.dev", "/")).toBe(
      "https://my-client.fly.dev",
    );
  });

  test("does not introduce double slashes", () => {
    expect(getWebClientUrl("https://my-client.fly.dev/", "/my-app/")).toBe(
      "https://my-client.fly.dev/my-app",
    );
  });
});
