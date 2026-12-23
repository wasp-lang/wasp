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

The component gets the rest of the meta as its `metastring`, e.g. a `title`.
*/

import type * as md from "mdast";
import type { MdxJsxFlowElement } from "mdast-util-mdx";
import type { Plugin } from "unified";
import { visit } from "unist-util-visit";
import { containsWaspCommand } from "../components/Commands/command";
import {
  assertCodeBlockIsInLanguage,
  makeCheckForCodeWithMeta,
  removeFlagFromCodeBlockMetaString,
} from "./util/code-blocks";

const META_FLAG = "auto-cli";
const SUPPORTED_LANGS = ["shell"] as const;

const isCodeWithAutoCliFlag = makeCheckForCodeWithMeta(META_FLAG);

const autoCLICodePlugin: Plugin<[], md.Root> = () => (tree, file) => {
  visit(tree, "code", (node, index, parent) => {
    if (!isCodeWithAutoCliFlag(node) || !parent || index === undefined) {
      return;
    }
    try {
      assertCodeBlockIsInLanguage(node, SUPPORTED_LANGS);
      parent.children.splice(
        index,
        1,
        createCommandBlockNode(
          node.value,
          removeFlagFromCodeBlockMetaString(node.meta, META_FLAG),
        ),
      );
    } catch (error) {
      file.fail(
        error instanceof Error ? error : new Error(String(error)),
        node.position,
      );
    }
  });
};

export default autoCLICodePlugin;

function createCommandBlockNode(
  code: string,
  metastring: string,
): MdxJsxFlowElement {
  const componentName = containsWaspCommand(code)
    ? "WaspCommandBlock"
    : "PackageManagerCommandBlock";

  return {
    type: "mdxJsxFlowElement",
    name: componentName,
    attributes: [
      { type: "mdxJsxAttribute", name: "code", value: code },
      ...(metastring
        ? [
            {
              type: "mdxJsxAttribute" as const,
              name: "metastring",
              value: metastring,
            },
          ]
        : []),
    ],
    children: [],
  };
}
