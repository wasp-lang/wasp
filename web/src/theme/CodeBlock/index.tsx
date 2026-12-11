import Link from "@docusaurus/Link";
import type { WrapperProps } from "@docusaurus/types";
import CodeBlock from "@theme-original/CodeBlock";
import type CodeBlockType from "@theme/CodeBlock";
import { type ReactNode } from "react";

type Props = WrapperProps<typeof CodeBlockType>;

const titleMetaRegex = /title=(["'])(?<title>.*?)\1/;
const hrefMetaRegex = /href=(["'])(?<href>.*?)\1/;

/**
 * Turns the code block title into a link when the code block's meta string
 * has an `href`, e.g. ```ts title="main.ts" href="https://example.com/main.ts"
 */
export default function CodeBlockWrapper(props: Props): ReactNode {
  const href = props.metastring?.match(hrefMetaRegex)?.groups?.href;
  const title = props.metastring?.match(titleMetaRegex)?.groups?.title;

  if (!href || !title) {
    return <CodeBlock {...props} />;
  }

  // Docusaurus prefers the meta string title over the `title` prop.
  const metastring = props.metastring
    ?.replace(titleMetaRegex, "")
    .replace(hrefMetaRegex, "");

  return (
    <CodeBlock
      {...props}
      metastring={metastring}
      title={<Link href={href}>{title}</Link>}
    />
  );
}
