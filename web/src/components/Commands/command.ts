import { isValidElement, type ReactNode } from "react";

/**
 * Reads a command passed as a fenced code block inside the component. The
 * code block keeps the command as written, with its indentation and `\` line
 * continuations.
 */
export function getCommandFromChildren(
  componentName: string,
  children: ReactNode,
): string | undefined {
  if (children === undefined) {
    return undefined;
  }
  const command = getFencedCodeBlockContent(children);
  if (command === undefined) {
    throw new Error(
      `${componentName} needs its command as a fenced code block, with an empty line before and after the block.`,
    );
  }
  return command.trim();
}

export function assertHasWaspCommand(
  componentName: string,
  command: string | undefined,
): asserts command is string {
  assertHasCommand(componentName, command);
  if (!isWaspCommand(command)) {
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

// MDX renders a fenced code block as a `pre` element around a `code` element.
function getFencedCodeBlockContent(children: ReactNode): string | undefined {
  if (!isValidElement<{ children?: ReactNode }>(children)) {
    return undefined;
  }
  const codeElement = children.props.children;
  if (!isValidElement<{ children?: ReactNode }>(codeElement)) {
    return undefined;
  }
  const content = codeElement.props.children;
  return typeof content === "string" ? content : undefined;
}

function isWaspCommand(command: string): boolean {
  return command
    .split("\n")
    .some((commandLine) => WASP_COMMAND_LINE.test(commandLine));
}

// Environment variables set for the command, then the arguments of `wasp`,
// e.g. `DATABASE_URL=... wasp db studio`.
const WASP_COMMAND_LINE = /^(?:\w+=\S+ )*wasp .+$/;
