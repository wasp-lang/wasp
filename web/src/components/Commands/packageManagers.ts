import { type ReactNode } from "react";

/**
 * The package managers the docs show commands for. Authors write a command
 * for the first one, npm, and `toPackageManagerCommands.ts` turns it into the
 * command of the others. Adding one here means teaching it there.
 */
export const PACKAGE_MANAGERS = [
  { name: "npm", label: "npm" },
  { name: "pnpm", label: "pnpm" },
  { name: "bun", label: "Bun" },
] as const;

export type PackageManagerName = (typeof PACKAGE_MANAGERS)[number]["name"];

/** A command written out for each package manager. */
export type PackageManagerCommands = Record<PackageManagerName, string>;

/**
 * Reads a command passed as children, e.g.
 * `<WaspCommand>{`wasp start`}</WaspCommand>`. MDX parses plain text children
 * as Markdown, so only a template literal works. MDX also drops the leading
 * spaces of each line, so the lines can't be indented.
 */
export function getCommandFromChildren(
  componentName: string,
  children: ReactNode,
): string | undefined {
  if (children === undefined) {
    return undefined;
  }
  if (typeof children !== "string") {
    throw new Error(
      `${componentName} needs its command as a template literal, e.g. {\`wasp start\`}.`,
    );
  }
  return children.trim();
}

/** The tab group that remembers the reader's package manager. */
export const PACKAGE_MANAGER_TAB_GROUP_ID = "package-manager";
