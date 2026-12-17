export function assertHasWaspCommand(
  componentName: string,
  command: string | undefined,
): asserts command is string {
  assertHasCommand(componentName, command);
  if (!isWaspCommand(command)) {
    throw new Error(
      `${componentName} got a command with no line that starts with \`wasp\`, ${JSON.stringify(command)}. Use PackageManagerCommand for an npm command, or plain code to keep a command like \`cd app && wasp dev\` as it is.`,
    );
  }
}

export function assertHasCommand(
  componentName: string,
  command: string | undefined,
): asserts command is string {
  if (!command?.trim()) {
    throw new Error(`${componentName} is missing its command.`);
  }
}

export function isWaspCommand(command: string): boolean {
  return command
    .split("\n")
    .some((commandLine) => WASP_COMMAND_LINE.test(commandLine.trim()));
}

// Environment variables set for the command, then the arguments of `wasp`,
// e.g. `DATABASE_URL=... wasp db studio`.
const WASP_COMMAND_LINE = /^(?:\w+=\S+ )*wasp .+$/;
