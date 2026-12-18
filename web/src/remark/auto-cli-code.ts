/*
Turns a `shell` code block tagged with `auto-cli` meta into a command block
component. Code with a line that runs `wasp` becomes a `WaspCommandBlock`, any
other code becomes a `PackageManagerCommandBlock`.

Input:

    ```shell auto-cli
    npm install
    wasp dev
    ```

Output:

    <WaspCommandBlock code={"npm install\nwasp dev"} />
*/

import type * as md from "mdast";
import type { MdxJsxFlowElement } from "mdast-util-mdx";
import type { Plugin } from "unified";
import { visit } from "unist-util-visit";
import { containsWaspCommand } from "../components/Commands/command";
import {
  assertCodeBlockIsInLanguage,
  codeBlockMetaStringToMap,
} from "./util/code-blocks";

const META_FLAG = "auto-cli";
const SUPPORTED_LANGS = ["shell"] as const;

const autoCliCodePlugin: Plugin<[], md.Root> = () => (tree, file) => {
  visit(tree, "code", (node, index, parent) => {
    if (!hasAutoCliFlag(node) || !parent || index === undefined) {
      return;
    }
    try {
      assertCodeBlockIsInLanguage(node, SUPPORTED_LANGS);
      assertHasOnlyAutoCliFlag(node);
      parent.children.splice(index, 1, createCommandBlockNode(node.value));
    } catch (error) {
      file.fail(
        error instanceof Error ? error : new Error(String(error)),
        node.position,
      );
    }
  });
};

export default autoCliCodePlugin;

function hasAutoCliFlag(node: md.Code): boolean {
  return codeBlockMetaStringToMap(node.meta ?? "").has(META_FLAG);
}

// The command block components show only the code, so any other meta would be
// dropped without a trace.
function assertHasOnlyAutoCliFlag(node: md.Code): void {
  if (node.meta?.trim() !== META_FLAG) {
    throw new Error(
      `An \`${META_FLAG}\` code block can't have other meta, found: ${node.meta}`,
    );
  }
}

function createCommandBlockNode(code: string): MdxJsxFlowElement {
  const componentName = containsWaspCommand(code)
    ? "WaspCommandBlock"
    : "PackageManagerCommandBlock";

  return {
    type: "mdxJsxFlowElement",
    name: componentName,
    attributes: [{ type: "mdxJsxAttribute", name: "code", value: code }],
    children: [],
  };
}
