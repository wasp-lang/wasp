import CodeBlock from "@theme/CodeBlock";
import { type ReactNode } from "react";
import { getCommandFromChildren } from "./commandProps";

/** Gets the npm command either as a prop or as children. */
export type PackageManagerCommandProps =
  | { npm: string; children?: never }
  | { npm?: never; children: string };

/**
 * Shows a package manager command as a code block, e.g.
 * `<PackageManagerCommand npm="npm install" />`. A command with several lines
 * reads better as children:
 *
 * ```mdx
 * <PackageManagerCommand>{`
 * npm install multer
 * npm install --save-dev @types/multer
 * `}</PackageManagerCommand>
 * ```
 */
// TODO(#2262): Show the command of the reader's package manager, once Wasp
// works with more than npm.
export default function PackageManagerCommand({
  npm,
  children,
}: PackageManagerCommandProps): ReactNode {
  const npmCommand =
    npm ?? getCommandFromChildren("PackageManagerCommand", children);
  // MDX props aren't type-checked, so a missing command only shows up here.
  if (!npmCommand) {
    throw new Error("PackageManagerCommand is missing the npm command.");
  }

  return <CodeBlock language="shell">{npmCommand.trim()}</CodeBlock>;
}
