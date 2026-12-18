import { type ReactNode } from "react";
import { assertContainsWaspCommand } from "./command";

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
  assertContainsWaspCommand(command);

  return <code>{command}</code>;
}
