import { matchRoutes } from "react-router";
import { describe, expect, it } from "vitest";
import { interpolatePath } from "../src/router/interpolatePath";

describe("interpolatePath", () => {
  it.each([
    ["/items/:id", { id: 0 }, "/items/0"],
    ["/items/:id/details", { id: 0 }, "/items/0/details"],
    ["/items/:id?", { id: 0 }, "/items/0"],
    ["/files/*", { "*": 0 }, "/files/0"],
    ["/items/:id", { id: 123 }, "/items/123"],
    ["/items/:id", { id: "0" }, "/items/0"],
    ["/items/:id?", {}, "/items"],
    ["/items/:id?/details", {}, "/items/details"],
    ["/items/:id?", { id: "" }, "/items"],
    ["/files/*", { "*": "a/b" }, "/files/a/b"],
    ["/items/:id", { id: "a/b" }, "/items/a%2Fb"],
    ["/items/:id", { id: "a?b#c" }, "/items/a%3Fb%23c"],
    ["/items/:id", { id: "a b%" }, "/items/a%20b%25"],
    ["/files/*", { "*": "a b/c?d" }, "/files/a%20b/c%3Fd"],
  ])("interpolates %s with %j as %s", (path, params, expected) => {
    expect(interpolatePath(path, params)).toBe(expected);
  });

  it("builds a matching path for a param with a literal suffix", () => {
    const path = interpolatePath("/feed/:name.xml", { name: "release" });

    expect(path).toBe("/feed/release.xml");
    const matches = matchRoutes([{ path: "/feed/:name.xml" }], path);
    expect(matches).not.toBeNull();
    expect(matches![0]!.params).toEqual({ name: "release" });
  });

  it("preserves the literal suffix when encoding the param", () => {
    expect(
      interpolatePath("/feed/:user-name.xml", { "user-name": "a/b" }),
    ).toBe("/feed/a%2Fb.xml");
  });

  it.each([
    [{ name: "release" }, "/feed/release.xml", { name: "release" }],
    [{}, "/feed/.xml", {}],
  ])(
    "builds a matching path for an optional param with a literal suffix using %j",
    (params, expectedPath, expectedParams) => {
      const path = interpolatePath("/feed/:name?.xml", params);

      expect(path).toBe(expectedPath);
      const matches = matchRoutes([{ path: "/feed/:name?.xml" }], path);
      expect(matches).not.toBeNull();
      expect(matches![0]!.params).toEqual(expectedParams);
    },
  );

  it.each([
    [{}, "/feed/entries", {}],
    [{ name: "release" }, "/feed/release.xml/entries", { name: "release" }],
  ])(
    "builds a matching path for an optional param and segment using %j",
    (params, expectedPath, expectedParams) => {
      const path = interpolatePath("/feed/:name?.xml?/entries", params);

      expect(path).toBe(expectedPath);
      const matches = matchRoutes(
        [{ path: "/feed/:name?.xml?/entries" }],
        path,
      );
      expect(matches).not.toBeNull();
      expect(matches![0]!.params).toEqual(expectedParams);
    },
  );

  it("builds the root path when the only optional param segment is omitted", () => {
    const path = interpolatePath("/:name?.xml?", {});

    expect(path).toBe("/");
    expect(matchRoutes([{ path: "/:name?.xml?" }], path)).not.toBeNull();
  });

  it("drops an optional param segment with a literal suffix when the param is missing", () => {
    const path = interpolatePath("/feed/:name.xml?", {});

    expect(path).toBe("/feed");
    expect(matchRoutes([{ path: "/feed/:name.xml?" }], path)).not.toBeNull();
  });

  it("keeps the literal suffix when an optional param is present", () => {
    expect(interpolatePath("/feed/:name.xml?", { name: "release" })).toBe(
      "/feed/release.xml",
    );
  });

  it("preserves zero with search parameters and a hash", () => {
    expect(
      interpolatePath("/items/:id", { id: 0 }, { tab: "info" }, "top"),
    ).toBe("/items/0?tab=info#top");
  });
});
