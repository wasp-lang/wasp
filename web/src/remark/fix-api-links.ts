import type * as md from "mdast";
import * as path from "node:path";
import type { Plugin } from "unified";
import { visit } from "unist-util-visit";

const CURRENT_API_FOLDER = "docs/api/";
const VERSIONED_API_FOLDER_REGEX = /^versioned_docs\/version-[^/]+\/api\//;
const URL_PREFIX = "https://wasp.sh";

/*
  Fixes links and anchors in the generated API docs:
  - Turns absolute URLs to the Wasp website itself into relative links, so they
    work both on the website and in generated markdown files, and can be checked
    for broken links. Versioned docs keep the absolute URLs, because a later
    version can remove the pages they link to.
  - Rewrites TypeDoc's empty `<a id="..."></a>` table anchors to `<ApiAnchor>`
    so Docusaurus registers their IDs with `useBrokenLinks`.
*/
const fixAPILinks: Plugin<[], md.Root> = () => (tree, file) => {
  const relativePath = path.relative(file.cwd, file.path);
  const isCurrentApiPage = relativePath.startsWith(CURRENT_API_FOLDER);
  const isVersionedApiPage = VERSIONED_API_FOLDER_REGEX.test(relativePath);

  if (isCurrentApiPage) {
    makeWaspLinksRelative(tree);
  }
  if (isCurrentApiPage || isVersionedApiPage) {
    registerAnchors(tree);
  }
};

function makeWaspLinksRelative(tree: md.Root): void {
  visit(tree, "link", (node) => {
    if (node.url.startsWith(URL_PREFIX)) {
      node.url = node.url.slice(URL_PREFIX.length);
    }
  });
}

function registerAnchors(tree: md.Root): void {
  // TypeDoc emits `<a id="..."></a>` inside Markdown table cells, which MDX
  // compiles as raw JSX instead of going through Docusaurus's anchor collector.
  // Swapping to `<ApiAnchor>` registers the ID with `useBrokenLinks`.
  visit(tree, "mdxJsxTextElement", (node) => {
    const attr = node.attributes[0];
    const isEmptyIdAnchor =
      node.name === "a" &&
      node.children.length === 0 &&
      node.attributes.length === 1 &&
      attr.type === "mdxJsxAttribute" &&
      attr.name === "id" &&
      typeof attr.value === "string" &&
      attr.value.length > 0;

    if (isEmptyIdAnchor) {
      node.name = "ApiAnchor";
    }
  });
}

export default fixAPILinks;
