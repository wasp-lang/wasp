import { describe, expect, it } from "vitest";
import {
  assertHasCommand,
  assertHasWaspCommand,
  getCommandFromChildren,
} from "./commandProps";

describe("getCommandFromChildren", () => {
  it("returns nothing when there are no children", () => {
    expect(getCommandFromChildren("WaspCommand", undefined)).toBeUndefined();
  });

  it("trims the line breaks around a template literal", () => {
    expect(
      getCommandFromChildren("WaspCommand", "\nnpm install\nwasp dev\n"),
    ).toBe("npm install\nwasp dev");
  });

  it("rejects children that MDX parsed as Markdown", () => {
    expect(() => getCommandFromChildren("WaspCommand", ["wasp dev"])).toThrow(
      "WaspCommand needs its command as a template literal",
    );
  });
});

describe("assertHasWaspCommand", () => {
  it.each([
    "wasp dev",
    "wasp db migrate-dev --name init",
    "DATABASE_URL=postgresql://localhost:5432/app wasp db studio",
    "A=1 B=2 wasp dev",
    "npm install\nwasp dev",
  ])("accepts %j", (command) => {
    expect(() => assertHasWaspCommand("WaspCommand", command)).not.toThrow();
  });

  it.each(["npm install", "wasp", "waspc dev", "cd app && wasp dev"])(
    "rejects %j, which has no line that runs wasp",
    (command) => {
      expect(() => assertHasWaspCommand("WaspCommand", command)).toThrow(
        "WaspCommand got a command that doesn't run `wasp`",
      );
    },
  );

  it("rejects a missing command", () => {
    expect(() => assertHasWaspCommand("InlineWaspCommand", undefined)).toThrow(
      "InlineWaspCommand is missing its command.",
    );
  });
});

describe("assertHasCommand", () => {
  it("accepts a command", () => {
    expect(() =>
      assertHasCommand("PackageManagerCommand", "npm install"),
    ).not.toThrow();
  });

  it.each([undefined, "", "   ", "\n"])(
    "rejects a missing command (%j)",
    (command) => {
      expect(() => assertHasCommand("PackageManagerCommand", command)).toThrow(
        "PackageManagerCommand is missing its command.",
      );
    },
  );
});
