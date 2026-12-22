import type { PostprocessOptions } from "fumadocs-mdx/config";

const WRAPPER_COMPONENTS = new Set([
  "ApiIndex",
  "ApiLinks",
  "ApiProperties",
  "Trackable",
  "TutorialAction",
]);
const VISUAL_ONLY_COMPONENTS = new Set(["InBlogCta", "WaspV1Signup"]);

/** Keeps the components as they are written in the source, except for the ones that add only noise. */
export const llmMarkdownOptions: Partial<PostprocessOptions> = {
  includeProcessedMarkdown: {
    output: "string",
    filterElement(node) {
      const name = "name" in node ? (node.name ?? "") : "";
      if (VISUAL_ONLY_COMPONENTS.has(name)) return false;
      return WRAPPER_COMPONENTS.has(name) ? "children-only" : true;
    },
  },
};
