import { type ReactNode } from "react";

/**
 * Reads a command passed as children, e.g.
 * `<WaspCommand>{`wasp dev`}</WaspCommand>`. MDX parses plain text children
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
      `${componentName} needs its command as a template literal, e.g. {\`wasp dev\`}.`,
    );
  }
  return children.trim();
}

/**
 * A command without `wasp` is the same however the reader runs Wasp, so it
 * doesn't belong in the Wasp command components.
 */
export function assertRunsWasp(
  componentName: string,
  command: string | undefined,
): asserts command is string {
  assertHasCommand(componentName, command);
  if (!runsWasp(command)) {
    throw new Error(
      `${componentName} got a command that doesn't run \`wasp\`, ${JSON.stringify(command)}. Use PackageManagerCommand or a code block instead.`,
    );
  }
}

/** MDX doesn't type-check props, so a missing command only shows up here. */
export function assertHasCommand(
  componentName: string,
  command: string | undefined,
): asserts command is string {
  if (!command?.trim()) {
    throw new Error(`${componentName} is missing its command.`);
  }
}

function runsWasp(command: string): boolean {
  return command
    .split("\n")
    .some((commandLine) => WASP_COMMAND_LINE.test(commandLine));
}

// Environment variables set for the command, then the arguments of `wasp`,
// e.g. `DATABASE_URL=... wasp db studio`.
const WASP_COMMAND_LINE = /^(?:\w+=\S+ )*wasp .+$/;
