import { createElement, type ReactElement } from "react";
import { describe, expect, it } from "vitest";
import {
  assertHasCommand,
  assertHasWaspCommand,
  getCommandFromChildren,
} from "./command";

describe("getCommandFromChildren", () => {
  it("returns nothing when there are no children", () => {
    expect(getCommandFromChildren("WaspCommand", undefined)).toBeUndefined();
  });

  it("reads the content of a fenced code block as it was written", () => {
    expect(
      getCommandFromChildren(
        "WaspCommand",
        fencedCodeBlock("wasp dev \\\n  --client-port 3000\n"),
      ),
    ).toBe("wasp dev \\\n  --client-port 3000");
  });

  it.each([
    ["a template literal", "wasp dev"],
    ["Markdown text", createElement("p", null, "wasp dev")],
    [
      "several code blocks",
      [fencedCodeBlock("npm install\n"), fencedCodeBlock("wasp dev\n")],
    ],
  ])("rejects %s", (_childrenKind, children) => {
    expect(() => getCommandFromChildren("WaspCommand", children)).toThrow(
      "WaspCommand needs its command as a fenced code block",
    );
  });
});

function fencedCodeBlock(content: string): ReactElement {
  return createElement("pre", null, createElement("code", null, content));
}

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
