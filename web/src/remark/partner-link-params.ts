import type * as md from "mdast";
import type { MdxJsxFlowElement, MdxJsxTextElement } from "mdast-util-mdx";
import type { Plugin } from "unified";
import { visit } from "unist-util-visit";

/**
  Maps a domain to the query params to add to links pointing at it. A domain
  also matches its subdomains (e.g. `example.com` matches `docs.example.com`).
*/
export type PartnerLinkParamsOptions = Record<string, Record<string, string>>;

/*
  This plugin adds query params (e.g. UTM tags) to every link pointing at a
  configured partner domain, so that we don't have to remember to add them by
  hand. Params already present in a link are left untouched.
*/
const partnerLinkParams: Plugin<[PartnerLinkParamsOptions], md.Root> = (
  options,
) => {
  const domains = Object.entries(options);

  const rewriteUrl = (url: string): string => {
    const parsedUrl = URL.parse(url);
    if (
      parsedUrl === null ||
      (parsedUrl.protocol !== "http:" && parsedUrl.protocol !== "https:")
    ) {
      return url;
    }

    const params = domains.find(([domain]) =>
      isSameOrSubdomain(parsedUrl.hostname, domain),
    )?.[1];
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

function isSameOrSubdomain(hostname: string, domain: string): boolean {
  return hostname === domain || hostname.endsWith(`.${domain}`);
}

export default partnerLinkParams;
