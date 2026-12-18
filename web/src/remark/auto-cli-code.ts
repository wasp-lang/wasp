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

The block can have a `title`, which the component gets as its `title`.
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
const TITLE_META = "title";
const SUPPORTED_LANGS = ["shell"] as const;

const autoCliCodePlugin: Plugin<[], md.Root> = () => (tree, file) => {
  visit(tree, "code", (node, index, parent) => {
    if (!hasAutoCliFlag(node) || !parent || index === undefined) {
      return;
    }
    try {
      assertCodeBlockIsInLanguage(node, SUPPORTED_LANGS);
      const meta = codeBlockMetaStringToMap(node.meta ?? "");
      assertHasOnlySupportedMeta(meta);
      parent.children.splice(
        index,
        1,
        createCommandBlockNode(node.value, meta.get(TITLE_META)),
      );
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

// The command block components show only the code and its title, so any other
// meta would be dropped without a trace.
function assertHasOnlySupportedMeta(
  meta: Map<string, string | undefined>,
): void {
  const unsupportedMetaNames = [...meta.keys()].filter(
    (metaName) => metaName !== META_FLAG && metaName !== TITLE_META,
  );
  if (unsupportedMetaNames.length > 0) {
    throw new Error(
      `An \`${META_FLAG}\` code block can only have a \`${TITLE_META}\` as other meta, found: ${unsupportedMetaNames.join(", ")}`,
    );
  }
}

function createCommandBlockNode(
  code: string,
  title: string | undefined,
): MdxJsxFlowElement {
  const componentName = containsWaspCommand(code)
    ? "WaspCommandBlock"
    : "PackageManagerCommandBlock";

  return {
    type: "mdxJsxFlowElement",
    name: componentName,
    attributes: [
      { type: "mdxJsxAttribute", name: "code", value: code },
      ...(title === undefined
        ? []
        : [{ type: "mdxJsxAttribute" as const, name: "title", value: title }]),
    ],
    children: [],
  };
}
