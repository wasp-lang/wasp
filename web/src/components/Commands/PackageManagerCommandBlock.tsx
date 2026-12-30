import CodeBlock from "@theme/CodeBlock";
import { type ReactNode } from "react";
import { assertNonEmptyCode } from "./command";

/** Shows package manager commands as a code block. */
export default function PackageManagerCommandBlock({
  code,
  metastring,
}: {
  /** The commands as you'd run them with npm, e.g. `npm install`. */
  code: string;
  /** The code block meta, e.g. `title="redeploy.sh" showLineNumbers`. */
  metastring?: string;
}): ReactNode {
  assertNonEmptyCode(code);

  return (
    <CodeBlock language="shell" metastring={metastring}>
      {code.trim()}
    </CodeBlock>
  );
}
