import type { Root } from "mdast";
import type {} from "mdast-util-directive";
import type { Transformer } from "unified";
import { SKIP, visit } from "unist-util-visit";

/*
We only use `:::` container directives. `remark-directive` also parses the
inline `:name` syntax, which would swallow text like ":D".
*/
export function remarkLiteralColons(): Transformer<Root> {
  return (tree) => {
    visit(tree, "textDirective", (node, index, parent) => {
      if (!parent || index === undefined) return;
      parent.children.splice(
        index,
        1,
        { type: "text", value: `:${node.name}` },
        ...node.children,
      );
      return [SKIP, index + 1];
    });
  };
}
