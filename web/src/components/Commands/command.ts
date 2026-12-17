export function assertHasWaspCommand(
  componentName: string,
  command: string | undefined,
): asserts command is string {
  assertHasCommand(componentName, command);
  if (!isWaspCommand(command)) {
    throw new Error(
      `${componentName} got a command that doesn't run \`wasp\`, ${JSON.stringify(command)}. Use PackageManagerCommand instead.`,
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

export function isWaspCommand(command: string): boolean {
  return command
    .split("\n")
    .some((commandLine) => WASP_COMMAND_LINE.test(commandLine));
}

// Environment variables set for the command, then the arguments of `wasp`,
// e.g. `DATABASE_URL=... wasp db studio`.
const WASP_COMMAND_LINE = /^(?:\w+=\S+ )*wasp .+$/;
