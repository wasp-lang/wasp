import { describe, expect, it } from "vitest";
import {
  capScopes,
  expandScopes,
  normalizeScopes,
  toggleScope,
} from "../src/scopes";

describe("scopes", () => {
  const scopes = {
    "links:read": { label: "View links" },
    "links:write": { label: "Edit links", implies: ["links:read"] },
    "links:admin": { label: "Administer links", implies: ["links:write"] },
    "analytics:read": { label: "View analytics" },
  };

  it("normalizes to declared scopes in declaration order", () => {
    expect(
      normalizeScopes(scopes, [
        "analytics:read",
        "nope",
        "links:read",
        "links:read",
      ]),
    ).toEqual(["links:read", "analytics:read"]);
  });

  it("expands implied scopes transitively", () => {
    expect(expandScopes(scopes, ["links:admin"])).toEqual([
      "links:read",
      "links:write",
      "links:admin",
    ]);
  });

  it("ticking a scope ticks what it implies and unticking unticks what implies it", () => {
    expect(toggleScope(scopes, [], "links:write", true)).toEqual([
      "links:read",
      "links:write",
    ]);
    expect(
      toggleScope(
        scopes,
        ["links:read", "links:write", "links:admin"],
        "links:read",
        false,
      ),
    ).toEqual([]);
    expect(
      toggleScope(
        scopes,
        ["links:read", "links:write", "analytics:read"],
        "links:write",
        false,
      ),
    ).toEqual(["links:read", "analytics:read"]);
  });

  it("caps a choice to what was requested", () => {
    expect(
      capScopes(scopes, ["links:write", "analytics:read"], ["links:write"]),
    ).toEqual(["links:read", "links:write"]);
  });
});
