// Shows a `shell` code block tagged with `command` meta through the command
// components, which show the command the way the reader runs it.

/*
A command with a line that runs `wasp` becomes a `WaspCommand`, any other
command becomes a `PackageManagerCommand`.

Example:

Input:

    ```shell command
    npm install
    wasp dev
    ```

Output:

    <WaspCommand command={"npm install\nwasp dev"} />

*/

import type * as md from "mdast";
import type { MdxJsxFlowElement } from "mdast-util-mdx";
import type { Plugin } from "unified";
import { visit } from "unist-util-visit";
import { isWaspCommand } from "../components/Commands/command";
import {
  assertCodeBlockIsInLanguage,
  codeBlockMetaStringToMap,
} from "./util/code-blocks";

const META_FLAG = "command";

const SUPPORTED_LANGS = ["shell"] as const;

const commandCodePlugin: Plugin<[], md.Root> = () => (tree, file) => {
  visit(tree, "code", (node, index, parent) => {
    if (!hasCommandFlag(node) || !parent || index === undefined) {
      return;
    }
    try {
      assertCodeBlockIsInLanguage(node, SUPPORTED_LANGS);
      assertHasNoOtherMeta(node);

      parent.children.splice(index, 1, createCommandComponent(node.value));
    } catch (error) {
      // We catch any thrown errors and annotate them as file errors, with the
      // code block position.
      file.fail(
        error instanceof Error ? error : new Error(String(error)),
        node.position,
      );
    }
  });
};

export default commandCodePlugin;

function hasCommandFlag(node: md.Code): boolean {
  return codeBlockMetaStringToMap(node.meta ?? "").has(META_FLAG);
}

// The command components show only the command, so any other meta would be
// dropped without a trace.
function assertHasNoOtherMeta(node: md.Code): void {
  if (node.meta?.trim() !== META_FLAG) {
    throw new Error(
      `A \`${META_FLAG}\` code block can't have other meta, found: ${node.meta}.`,
    );
  }
}

function createCommandComponent(command: string): MdxJsxFlowElement {
  const [componentName, commandParamName] = isWaspCommand(command)
    ? ["WaspCommand", "command"]
    : ["PackageManagerCommand", "npm"];

  return {
    type: "mdxJsxFlowElement",
    name: componentName,
    attributes: [
      { type: "mdxJsxAttribute", name: commandParamName, value: command },
    ],
    children: [],
  };
}
