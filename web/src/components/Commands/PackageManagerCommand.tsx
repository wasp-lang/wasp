import CodeBlock from "@theme/CodeBlock";
import TabItem from "@theme/TabItem";
import Tabs from "@theme/Tabs";
import { type ReactNode } from "react";
import {
  getCommandFromChildren,
  PACKAGE_MANAGER_TAB_GROUP_ID,
  PACKAGE_MANAGERS,
  type PackageManagerCommands,
  type PackageManagerName,
} from "./packageManagers";
import { fromNpmCommand } from "./toPackageManagerCommands";

/**
 * Gets the npm command either as a prop or as children. The commands of the
 * other package managers follow from it. Pass another package manager's
 * command only when it isn't what follows, e.g. `pnpm="pnpm exec vite build"`
 * for `npx vite build`, which would become `pnpm dlx vite build`.
 */
export type PackageManagerCommandProps =
  | (Pick<PackageManagerCommands, "npm"> &
      Partial<PackageManagerCommands> & { children?: never })
  | (Partial<Record<PackageManagerName, never>> & { children: string });

/**
 * Shows a shell command in the reader's package manager, e.g.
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
export default function PackageManagerCommand({
  children,
  ...commandProps
}: PackageManagerCommandProps): ReactNode {
  const npmCommand =
    commandProps.npm ??
    getCommandFromChildren("PackageManagerCommand", children);
  // MDX props aren't type-checked, so a missing command only shows up here.
  if (!npmCommand) {
    throw new Error(
      `PackageManagerCommand is missing the npm command in ${JSON.stringify(commandProps)}.`,
    );
  }
  const commands: PackageManagerCommands = {
    ...fromNpmCommand(npmCommand),
    ...commandProps,
  };

  const distinctCommands = new Set(
    PACKAGE_MANAGERS.map(({ name }) => commands[name]),
  );
  if (distinctCommands.size === 1) {
    // Every package manager runs the same command, so there's nothing to pick.
    return <ShellCodeBlock command={commands[PACKAGE_MANAGERS[0].name]} />;
  }
  return (
    <Tabs groupId={PACKAGE_MANAGER_TAB_GROUP_ID}>
      {PACKAGE_MANAGERS.map(({ name, label }) => (
        <TabItem key={name} value={name} label={label}>
          <ShellCodeBlock command={commands[name]} />
        </TabItem>
      ))}
    </Tabs>
  );
}

function ShellCodeBlock({ command }: { command: string }): ReactNode {
  return <CodeBlock language="shell">{command.trim()}</CodeBlock>;
}
