import { type ReactNode } from "react";
import { assertHasWaspCommand } from "./command";

// TODO(#4434): Show the command the way the reader runs Wasp, in the form
// they picked in a `WaspCommand` block.
/**
 * Shows a Wasp command inside a sentence, e.g.
 * `<InlineWaspCommand command="wasp dev" />`.
 */
export default function InlineWaspCommand({
  command,
}: {
  /** The command as you'd run it with the global Wasp CLI, e.g. `wasp dev`. */
  command: string;
}): ReactNode {
  assertHasWaspCommand("InlineWaspCommand", command);

  return <code>{command}</code>;
}
