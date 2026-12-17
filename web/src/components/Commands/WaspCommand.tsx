import { type ReactNode } from "react";
import { assertHasWaspCommand } from "./command";
import PackageManagerCommand from "./PackageManagerCommand";

/** Shows a Wasp command as a code block. */
// TODO(#4434): Show the command the way the reader runs Wasp, through their
// package manager or with the global Wasp CLI.
export default function WaspCommand({
  command,
}: {
  /** The command as you'd run it with the global Wasp CLI, e.g. `wasp dev`. */
  command: string;
}): ReactNode {
  assertHasWaspCommand("WaspCommand", command);

  // The command can have package manager lines too, e.g. `npm install`.
  return <PackageManagerCommand npm={command} />;
}
