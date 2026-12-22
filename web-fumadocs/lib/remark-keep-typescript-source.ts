import { replaceSource } from "fumadocs-core/mdx-plugins/stringifier";
import type { Root } from "mdast";
import type { Transformer } from "unified";
import { visit } from "unist-util-visit";

/*
`remarkTypeScriptToJavaScript` replaces a code block with generated tabs, which
have no Markdown source. We keep the TypeScript version for LLMs and search.
*/
export function remarkKeepTypeScriptSource(): Transformer<Root> {
  return (tree, file) => {
    visit(tree, "code", (node) => {
      if (!node.meta?.includes("ts2js")) return;
      const meta = node.meta.replace(/\s*ts2js(='[^']*')?/, "");
      const info = [node.lang, meta.trim()].filter(Boolean).join(" ");
      replaceSource(file, node, `\`\`\`${info}\n${node.value}\n\`\`\``);
    });
  };
}
