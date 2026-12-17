import { type ReactNode } from "react";
import { assertHasWaspCommand, getCommandFromChildren } from "./command";
import PackageManagerCommand from "./PackageManagerCommand";

/** Takes the command either as a param or as children. */
export type WaspCommandProps =
  | { command: string; children?: never }
  | { command?: never; children: ReactNode };

/**
 * Shows a Wasp command as a code block, e.g.
 * `<WaspCommand command="wasp dev" />`.
 *
 * A command with several lines goes in a code block:
 *
 * ````mdx
 * <WaspCommand>
 *
 * ```shell
 * npm install
 * wasp dev
 * ```
 *
 * </WaspCommand>
 * ````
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
