import CodeBlock from "@theme/CodeBlock";
import { type ReactNode } from "react";
import { assertHasCommand } from "./command";

/**
 * Shows a package manager command as a code block. The docs write it as a
 * `shell` code block with the `command` meta, which
 * `src/remark/command-code.ts` turns into this component.
 */
// TODO(#2262): Show the command of the reader's package manager, once Wasp
// works with more than npm.
export default function PackageManagerCommand({
  npm,
}: {
  /** The command as you'd run it with npm, e.g. `npm install`. */
  npm: string;
}): ReactNode {
  assertHasCommand("PackageManagerCommand", npm);

  return <CodeBlock language="shell">{npm.trim()}</CodeBlock>;
}
