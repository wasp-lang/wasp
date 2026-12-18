import type * as md from "mdast";
import { unified } from "unified";
import { describe, expect, it } from "vitest";
import autoCliCodePlugin from "./auto-cli-code";

describe("autoCliCodePlugin", () => {
  it("turns code that runs wasp into a WaspCommandBlock", async () => {
    const code = "npm install\nwasp dev \\\n  --client-port 3000";

    expect(await transform(shellCodeBlock("auto-cli", code))).toEqual({
      type: "mdxJsxFlowElement",
      name: "WaspCommandBlock",
      attributes: [{ type: "mdxJsxAttribute", name: "code", value: code }],
      children: [],
    });
  });

  it("turns any other code into a PackageManagerCommandBlock", async () => {
    expect(await transform(shellCodeBlock("auto-cli", "npm install"))).toEqual({
      type: "mdxJsxFlowElement",
      name: "PackageManagerCommandBlock",
      attributes: [
        { type: "mdxJsxAttribute", name: "code", value: "npm install" },
      ],
      children: [],
    });
  });

  it("finds a Wasp command on an indented line", async () => {
    const code = "npm install\n  wasp dev";

    expect(await transform(shellCodeBlock("auto-cli", code))).toEqual({
      type: "mdxJsxFlowElement",
      name: "WaspCommandBlock",
      attributes: [{ type: "mdxJsxAttribute", name: "code", value: code }],
      children: [],
    });
  });

  it("leaves a code block with the auto-cli flag in its title alone", async () => {
    const codeBlock: md.Code = {
      type: "code",
      lang: "js",
      meta: "title='Mark it as auto-cli'",
      value: "const a = 1;",
    };

    expect(await transform(codeBlock)).toEqual(codeBlock);
  });

  it("leaves a code block without the auto-cli flag alone", async () => {
    const codeBlock = shellCodeBlock(null, "wasp dev");

    expect(await transform(codeBlock)).toEqual(codeBlock);
  });

  it("rejects an auto-cli code block in another language", async () => {
    await expect(
      transform({ ...shellCodeBlock("auto-cli", "wasp dev"), lang: "bash" }),
    ).rejects.toThrow("Found unexpected language: bash.");
  });

  it("passes the title on to the component", async () => {
    expect(
      await transform(
        shellCodeBlock('title="redeploy.sh" auto-cli', "wasp build"),
      ),
    ).toEqual({
      type: "mdxJsxFlowElement",
      name: "WaspCommandBlock",
      attributes: [
        { type: "mdxJsxAttribute", name: "code", value: "wasp build" },
        { type: "mdxJsxAttribute", name: "title", value: "redeploy.sh" },
      ],
      children: [],
    });
  });

  it("rejects meta other than the title next to the auto-cli flag", async () => {
    await expect(
      transform(shellCodeBlock("auto-cli showLineNumbers {1}", "wasp dev")),
    ).rejects.toThrow(
      "An `auto-cli` code block can only have a `title` as other meta, found: showLineNumbers, {1}",
    );
  });
});

async function transform(codeBlock: md.Code): Promise<md.RootContent> {
  const tree: md.Root = { type: "root", children: [codeBlock] };
  const transformedTree = await unified().use(autoCliCodePlugin).run(tree);
  return transformedTree.children[0];
}

function shellCodeBlock(meta: string | null, value: string): md.Code {
  return { type: "code", lang: "shell", meta, value };
}
