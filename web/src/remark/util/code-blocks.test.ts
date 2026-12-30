import { describe, expect, it } from "vitest";
import {
  codeBlockMetaStringFromMap,
  codeBlockMetaStringToMap,
  removeFlagFromCodeBlockMetaString,
} from "./code-blocks";

describe("codeBlockMetaStringToMap", () => {
  it("reads flags and double-quoted values", () => {
    expect(codeBlockMetaStringToMap('title="src/a b.ts" auto-js')).toEqual(
      new Map([
        ["title", "src/a b.ts"],
        ["auto-js", undefined],
      ]),
    );
  });

  it("keeps the words of a single-quoted value out of the flags", () => {
    expect(
      codeBlockMetaStringToMap("title='Copy this command to a file'"),
    ).toEqual(new Map([["title", "Copy this command to a file"]]));
  });
});

describe("codeBlockMetaStringFromMap", () => {
  it("single-quotes a value that has a double quote in it", () => {
    const meta = new Map([
      ["title", 'The "main" file'],
      ["auto-js", undefined],
    ]);

    expect(codeBlockMetaStringFromMap(meta)).toBe(
      "title='The \"main\" file' auto-js",
    );
  });
});

describe("removeFlagFromCodeBlockMetaString", () => {
  it.each([
    ["auto-cli", ""],
    ["auto-cli showLineNumbers=3 {1,3}", "showLineNumbers=3 {1,3}"],
    ["showLineNumbers=3  auto-cli", "showLineNumbers=3"],
    ["title='Use auto-cli here' auto-cli", "title='Use auto-cli here'"],
    ["auto-cli-extra", "auto-cli-extra"],
  ])("removes only the flag from %j", (metaString, expected) => {
    expect(removeFlagFromCodeBlockMetaString(metaString, "auto-cli")).toBe(
      expected,
    );
  });
});
