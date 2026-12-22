import FumadocsLink from "fumadocs-core/link";
import {
  Children,
  type ReactElement,
  type ReactNode,
  cloneElement,
  isValidElement,
} from "react";

/** The URLs of the types that a page mentions, by name. */
export type TypeLinks = Record<string, string>;

type ParentElement = ReactElement<{ children?: ReactNode }>;
type HtmlElement = ReactElement<{
  dangerouslySetInnerHTML: { __html: string };
}>;

const IDENTIFIER = /([A-Za-z_$][\w$]*)/;
const LINK_CLASS = "api-type-link";

/** Links the names of the types in code to their pages. */
export function ApiLinks({
  links,
  children,
}: {
  links: TypeLinks;
  children: ReactNode;
}) {
  return linkTypes(children, links);
}

export function linkTypes(
  node: ReactNode,
  links: TypeLinks,
  isInCode = false,
): ReactNode {
  return Children.map(node, (child) => {
    if (typeof child === "string") {
      return isInCode ? linkNames(child, links) : child;
    }
    if (isHtmlElement(child)) {
      const { __html } = child.props.dangerouslySetInnerHTML;
      return cloneElement(child, {
        dangerouslySetInnerHTML: { __html: linkNamesInHtml(__html, links) },
      });
    }
    if (!isParentElement(child) || "href" in child.props) return child;
    const isCode = isInCode || child.type === "code";
    return cloneElement(
      child,
      undefined,
      linkTypes(child.props.children, links, isCode),
    );
  });
}

export function isParentElement(node: ReactNode): node is ParentElement {
  return (
    isValidElement<{ children?: ReactNode }>(node) &&
    node.props.children !== undefined
  );
}

// Fumadocs renders highlighted code blocks as HTML.
function isHtmlElement(node: ReactNode): node is HtmlElement {
  return (
    isValidElement<object>(node) && "dangerouslySetInnerHTML" in node.props
  );
}

function linkNames(code: string, links: TypeLinks): ReactNode[] {
  return code.split(IDENTIFIER).map((part, index) =>
    Object.hasOwn(links, part) ? (
      <FumadocsLink key={index} href={links[part]} className={LINK_CLASS}>
        {part}
      </FumadocsLink>
    ) : (
      part
    ),
  );
}

function linkNamesInHtml(html: string, links: TypeLinks): string {
  const linkText = (text: string) =>
    text
      .split(IDENTIFIER)
      .map((part) =>
        Object.hasOwn(links, part)
          ? `<a href="${links[part]}" class="${LINK_CLASS}">${part}</a>`
          : part,
      )
      .join("");
  return html.replace(/>([^<]+)</g, (_match, text) => `>${linkText(text)}<`);
}
