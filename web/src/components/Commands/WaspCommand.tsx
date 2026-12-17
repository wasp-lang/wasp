import { type ReactNode } from "react";
import { assertHasWaspCommand, getCommandFromChildren } from "./commandProps";
import PackageManagerCommand from "./PackageManagerCommand";

/**
 * Gets the command either as a prop or as children, written as you'd run it
 * with the global Wasp CLI and npm, e.g. `wasp dev`.
 */
export type WaspCommandProps =
  | { command: string; children?: never }
  | { command?: never; children: string };

/**
 * Shows a Wasp command as a code block, e.g.
 * `<WaspCommand command="wasp dev" />`. A command with several lines reads
 * better as children:
 *
 * ```mdx
 * <WaspCommand>{`
 * npm install
 * wasp dev
 * `}</WaspCommand>
 * ```
 */
// TODO(#4434): Show the command the way the reader runs Wasp, through their
// package manager or with the global Wasp CLI.
export default function WaspCommand({
  command: commandProp,
  children,
}: WaspCommandProps): ReactNode {
  const command =
    commandProp ?? getCommandFromChildren("WaspCommand", children);
  assertHasWaspCommand("WaspCommand", command);

  // The command can have package manager lines too, e.g. `npm install`.
  return <PackageManagerCommand npm={command} />;
}
