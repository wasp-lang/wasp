import { createElement, type ReactElement } from "react";
import { describe, expect, it, vi } from "vitest";
import { assertHasCommand, assertHasWaspCommand, getCommand } from "./command";

// Docusaurus only resolves `@theme` imports in its own build.
vi.mock("@theme/MDXComponents/Pre", () => ({ default: "pre" }));

describe("getCommand", () => {
  it("returns the param when there are no children", () => {
    expect(getCommand("WaspCommand", "wasp dev", undefined)).toBe("wasp dev");
  });

  it("returns nothing when there is no param and no children", () => {
    expect(getCommand("WaspCommand", undefined, undefined)).toBeUndefined();
  });

  it("reads the content of a fenced code block as it was written", () => {
    expect(
      getCommand(
        "WaspCommand",
        undefined,
        fencedCodeBlock("wasp dev \\\n  --client-port 3000\n"),
      ),
    ).toBe("wasp dev \\\n  --client-port 3000");
  });

  it("rejects a param together with a fenced code block", () => {
    expect(() =>
      getCommand("WaspCommand", "wasp compile", fencedCodeBlock("npm test\n")),
    ).toThrow(
      "WaspCommand got its command both as a param and as a code block",
    );
  });

  it.each([
    ["a template literal", "wasp dev"],
    ["plain text", createElement("p", null, "wasp dev")],
    [
      "formatted text",
      createElement("p", null, createElement("strong", null, "wasp dev")),
    ],
    [
      "inline code",
      createElement("p", null, createElement("code", null, "wasp dev")),
    ],
    [
      "several code blocks",
      [fencedCodeBlock("npm install\n"), fencedCodeBlock("wasp dev\n")],
    ],
  ])("rejects %s as children", (_childrenKind, children) => {
    expect(() => getCommand("WaspCommand", undefined, children)).toThrow(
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
