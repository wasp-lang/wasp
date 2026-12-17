import type * as md from "mdast";
import { unified } from "unified";
import { describe, expect, it } from "vitest";
import commandCodePlugin from "./command-code";

describe("commandCodePlugin", () => {
  it("turns a command that runs wasp into a WaspCommand", async () => {
    const command = "npm install\nwasp dev \\\n  --client-port 3000";

    expect(await transform(shellCodeBlock("command", command))).toEqual({
      type: "mdxJsxFlowElement",
      name: "WaspCommand",
      attributes: [
        { type: "mdxJsxAttribute", name: "command", value: command },
      ],
      children: [],
    });
  });

  it("turns any other command into a PackageManagerCommand", async () => {
    expect(await transform(shellCodeBlock("command", "npm install"))).toEqual({
      type: "mdxJsxFlowElement",
      name: "PackageManagerCommand",
      attributes: [
        { type: "mdxJsxAttribute", name: "npm", value: "npm install" },
      ],
      children: [],
    });
  });

  it("finds a command that runs wasp on an indented line", async () => {
    const command = "npm install\n  wasp dev";

    expect(await transform(shellCodeBlock("command", command))).toEqual({
      type: "mdxJsxFlowElement",
      name: "WaspCommand",
      attributes: [
        { type: "mdxJsxAttribute", name: "command", value: command },
      ],
      children: [],
    });
  });

  it("leaves a code block with the word command in its title alone", async () => {
    const codeBlock: md.Code = {
      type: "code",
      lang: "js",
      meta: "title='Copy this command to a file'",
      value: "const a = 1;",
    };

    expect(await transform(codeBlock)).toEqual(codeBlock);
  });

  it("leaves a code block without the command meta alone", async () => {
    const codeBlock = shellCodeBlock(null, "wasp dev");

    expect(await transform(codeBlock)).toEqual(codeBlock);
  });

  it("rejects a command code block in another language", async () => {
    await expect(
      transform({ ...shellCodeBlock("command", "wasp dev"), lang: "bash" }),
    ).rejects.toThrow("Found unexpected language: bash.");
  });

  it("rejects other meta next to the command meta", async () => {
    await expect(
      transform(shellCodeBlock('command title="Terminal"', "wasp dev")),
    ).rejects.toThrow("A `command` code block can't have other meta");
  });
});

async function transform(codeBlock: md.Code): Promise<md.RootContent> {
  const tree: md.Root = { type: "root", children: [codeBlock] };
  const transformedTree = await unified().use(commandCodePlugin).run(tree);
  return transformedTree.children[0];
}

function shellCodeBlock(meta: string | null, value: string): md.Code {
  return { type: "code", lang: "shell", meta, value };
}
