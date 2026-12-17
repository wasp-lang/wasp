import CodeBlock from "@theme/CodeBlock";
import { type ReactNode } from "react";
import { assertHasCommand, getCommandFromChildren } from "./command";

/** Takes the npm command either as a param or as children. */
export type PackageManagerCommandProps =
  | { npm: string; children?: never }
  | { npm?: never; children: ReactNode };

/**
 * Shows a package manager command as a code block, e.g.
 * `<PackageManagerCommand npm="npm install" />`.
 *
 * A command with several lines goes in a code block:
 *
 * ````mdx
 * <PackageManagerCommand>
 *
 * ```shell
 * npm install multer
 * npm install --save-dev @types/multer
 * ```
 *
 * </PackageManagerCommand>
 * ````
 */
// TODO(#2262): Show the command of the reader's package manager, once Wasp
// works with more than npm.
export default function PackageManagerCommand({
  npm,
  children,
}: PackageManagerCommandProps): ReactNode {
  const npmCommand =
    npm ?? getCommandFromChildren("PackageManagerCommand", children);
  assertHasCommand("PackageManagerCommand", npmCommand);

  return <CodeBlock language="shell">{npmCommand.trim()}</CodeBlock>;
}
