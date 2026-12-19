import type * as hast from "hast";
import { defaultHandlers, type State } from "hast-util-to-mdast";
import type * as mdast from "mdast";
import { SKIP, visit } from "unist-util-visit";
import { hasClass } from "../hast-helpers";
import {
  DOCUSAURUS_CODE_BLOCK_CLASS,
  docusaurusCodeBlockToMdast,
} from "./docusaurus-code-block";

const SHELL_LANGUAGES = ["shell", "sh", "bash"];

/**
 * Converts a table cell to Markdown. A Markdown table cell is a single line,
 * so it can't hold a code block. We write a code block in a cell as inline
 * code instead.
 *
 * @example
 * Source HTML:
 * ```html
 * <td><div class="theme-code-block language-shell">...npm install lucia@3...</div></td>
 * ```
 *
 * Generated markdown without this function:
 * ````md
 * | ```shell
 * npm install lucia@3
 * ``` |
 * ````
 * Generated markdown with this function:
 * ```md
 * | `npm install lucia@3` |
 * ```
 */
export function docusaurusTableCellToMdast(
  state: State,
  tableCell: hast.Element,
): mdast.TableCell {
  const tableCellWithInlineCode = structuredClone(tableCell);
  visit(tableCellWithInlineCode, "element", (element, index, parent) => {
    if (
      hasClass(element, DOCUSAURUS_CODE_BLOCK_CLASS) &&
      parent &&
      index !== undefined
    ) {
      parent.children[index] = codeBlockToInlineCode(element);
      return SKIP;
    }
  });
  return defaultHandlers.td(state, tableCellWithInlineCode);
}

function codeBlockToInlineCode(codeBlock: hast.Element): hast.Element {
  const code = docusaurusCodeBlockToMdast(codeBlock);
  const isShellCode = SHELL_LANGUAGES.includes(code.lang ?? "");
  const codeLines = code.value.split("\n");
  return {
    type: "element",
    tagName: "code",
    properties: {},
    children: [
      {
        type: "text",
        // Shell commands on separate lines run one after the other, which
        // `&&` says on a single line.
        value: codeLines.join(isShellCode ? " && " : " "),
      },
    ],
  };
}
