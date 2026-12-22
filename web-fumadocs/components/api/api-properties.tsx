import {
  Children,
  type ReactElement,
  type ReactNode,
  cloneElement,
} from "react";
import { type TypeLinks, isParentElement, linkTypes } from "./api-links";

interface ApiPropertiesProps {
  links: TypeLinks;
  /** Adds an anchor to each property, e.g. `app-type` gives `#app-type-auth`. */
  idPrefix?: string;
  nested?: boolean;
  /** A Markdown list, where each item starts with the name and the type. */
  children: ReactNode;
}

export function ApiProperties({
  links,
  idPrefix,
  nested = false,
  children,
}: ApiPropertiesProps) {
  const list = linkTypes(children, links);
  const properties = idPrefix ? addPropertyIds(list, idPrefix) : list;

  if (nested) {
    return (
      <details className="api-nested">
        <summary>Show properties</summary>
        <div className="api-properties">{properties}</div>
      </details>
    );
  }
  return <div className="api-properties">{properties}</div>;
}

/** Styles a Markdown list of links with descriptions. */
export function ApiIndex({ children }: { children: ReactNode }) {
  return <div className="api-index">{children}</div>;
}

function addPropertyIds(node: ReactNode, idPrefix: string): ReactNode {
  return Children.map(node, (child) => {
    if (!isParentElement(child)) return child;
    if (child.type === "ul") {
      return cloneElement(
        child,
        undefined,
        addPropertyIds(child.props.children, idPrefix),
      );
    }
    if (child.type === "li") {
      const name = getPropertyName(child);
      return cloneElement(child as ReactElement<{ id?: string }>, {
        id: `${idPrefix}-${name.toLowerCase()}`,
      });
    }
    return child;
  });
}

function getPropertyName(node: ReactNode): string {
  const strong = findElement(node, "strong");
  return strong ? getText(strong).replace(/\?$/, "") : "";
}

function findElement(
  node: ReactNode,
  type: string,
): ReactElement<{ children?: ReactNode }> | undefined {
  for (const child of Children.toArray(node)) {
    if (!isParentElement(child)) continue;
    if (child.type === type) return child;
    const found = findElement(child.props.children, type);
    if (found) return found;
  }
}

function getText(node: ReactNode): string {
  return Children.toArray(node)
    .map((child) =>
      isParentElement(child) ? getText(child.props.children) : String(child),
    )
    .join("");
}
