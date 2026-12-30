import { type ReactNode } from "react";
import { assertNonEmptyCode } from "./command";

/**
 * Shows a package manager command inside a sentence, e.g.
 * `<InlinePackageManagerCommand command="npm install" />`.
 */
export default function InlinePackageManagerCommand({
  command,
}: {
  /** The command as you'd run it with npm, e.g. `npm install`. */
  command: string;
}): ReactNode {
  assertNonEmptyCode(command);

  return <code>{command}</code>;
}
