export function assertContainsWaspCommand(
  code: string | undefined,
): asserts code is string {
  assertNonEmptyCode(code);
  if (!containsWaspCommand(code)) {
    throw new Error(
      `Code doesn't contain a \`wasp\` command, ${JSON.stringify(code)}`,
    );
  }
}

export function assertNonEmptyCode(
  code: string | undefined,
): asserts code is string {
  if (!code?.trim()) {
    throw new Error("Code is empty");
  }
}

export function containsWaspCommand(code: string): boolean {
  return code
    .split("\n")
    .some((line) => WASP_COMMAND_LINE_REGEX.test(line.trim()));
}

// Environment variables set for the command, then `wasp` and its arguments,
// e.g. `DATABASE_URL=... wasp db studio`.
const WASP_COMMAND_LINE_REGEX = /^(?:\w+=\S+ )*wasp(?: .+)?$/;
