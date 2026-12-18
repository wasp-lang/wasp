import CodeBlock from "@theme/CodeBlock";
import { type ReactNode } from "react";
import { assertNonEmptyCode } from "./command";

/** Shows package manager commands as a code block. */
export default function PackageManagerCommandBlock({
  code,
  title,
}: {
  /** The commands as you'd run them with npm, e.g. `npm install`. */
  code: string;
  title?: string;
}): ReactNode {
  assertNonEmptyCode(code);

  return (
    <CodeBlock language="shell" title={title}>
      {code.trim()}
    </CodeBlock>
  );
}
