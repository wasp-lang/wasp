import type * as md from "mdast";
import type { MdxJsxFlowElement, MdxJsxTextElement } from "mdast-util-mdx";
import type { Plugin } from "unified";
import { visit } from "unist-util-visit";

export type PartnerLinkParamsOptions = {
  /**
   * Each rule adds its `params` to links whose URL matches its `matcher`. Only
   * the first matching rule applies.
   */
  rules: {
    /**
     * Use URLPattern syntax:
     * https://developer.mozilla.org/en-US/docs/Web/API/URL_Pattern_API#pattern_syntax
     */
    matcher: URLPatternInput;
    params: Record<string, string>;
  }[];
};

/*
  This plugin adds query params (e.g. UTM tags) to every link pointing at a
  configured partner URL, so that we don't have to remember to add them by
  hand. Params already present in a link are left untouched.
*/
const partnerLinkParams: Plugin<[PartnerLinkParamsOptions], md.Root> = (
  options,
) => {
  const rules = options.rules.map(({ matcher, params }) => ({
    pattern: new URLPattern(matcher),
    params,
  }));

  const rewriteUrl = (url: string): string => {
    const parsedUrl = URL.parse(url);
    if (!parsedUrl) return url;

    const params = rules.find(({ pattern }) => pattern.test(parsedUrl))?.params;
    if (!params) return url;

    for (const [key, value] of Object.entries(params)) {
      if (!parsedUrl.searchParams.has(key)) {
        parsedUrl.searchParams.set(key, value);
      }
    }
    return parsedUrl.href;
  };

  return (tree) => {
    visit(tree, (node) => {
      if (node.type === "link" || node.type === "definition") {
        node.url = rewriteUrl(node.url);
      } else if (
        node.type === "mdxJsxFlowElement" ||
        node.type === "mdxJsxTextElement"
      ) {
        rewriteJsxHref(node, rewriteUrl);
      }
    });
  };
};

function rewriteJsxHref(
  node: MdxJsxFlowElement | MdxJsxTextElement,
  rewriteUrl: (url: string) => string,
): void {
  if (node.name !== "a") return;
  for (const attribute of node.attributes) {
    if (
      attribute.type === "mdxJsxAttribute" &&
      attribute.name === "href" &&
      typeof attribute.value === "string"
    ) {
      attribute.value = rewriteUrl(attribute.value);
    }
  }
}

export default partnerLinkParams;
