import { defaultHandlers } from "hast-util-to-mdast";
import { Options as RehypeRemarkOptions } from "rehype-remark";
import {
  DOCUSAURUS_ADMONITION_CLASS,
  docusaurusAdmonitionToMdast,
} from "./handlers/docusaurus-admonition";
import {
  DOCUSAURUS_CODE_BLOCK_CLASS,
  docusaurusCodeBlockToMdast,
} from "./handlers/docusaurus-code-block";
import { docusaurusTableCellToMdast } from "./handlers/docusaurus-table-cell";
import {
  DOCUSAURUS_TABS_CLASS,
  docusaurusTabsToMdast,
} from "./handlers/docusaurus-tabs";
import { iframeToMdast, imageToMdast } from "./handlers/media";
import { hasClass } from "./hast-helpers";

export const docusaurusHtmlToMdHandlers: RehypeRemarkOptions = {
  handlers: {
    // Preserve empty `<a id="...">` anchors (e.g. TypeDoc table row anchors) as
    // raw HTML. The default `a` handler turns them into empty links and drops `id`.
    a(state, element) {
      const id = element.properties?.id;
      if (
        element.properties?.href === undefined &&
        typeof id === "string" &&
        id.length > 0 &&
        element.children.length === 0
      ) {
        return { type: "html", value: `<a id="${id}"></a>` };
      }
      return defaultHandlers.a(state, element);
    },
    div(state, element) {
      if (hasClass(element, DOCUSAURUS_CODE_BLOCK_CLASS)) {
        return docusaurusCodeBlockToMdast(element);
      }
      if (hasClass(element, DOCUSAURUS_ADMONITION_CLASS)) {
        return docusaurusAdmonitionToMdast(state, element);
      }
      if (hasClass(element, DOCUSAURUS_TABS_CLASS)) {
        return docusaurusTabsToMdast(state, element);
      }
      return state.all(element);
    },
    iframe(_state, element) {
      return iframeToMdast(element);
    },
    img(_state, element) {
      return imageToMdast(element);
    },
    td(state, element) {
      return docusaurusTableCellToMdast(state, element);
    },
  },
};
