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
  return WASP_COMMAND_REGEX.test(code);
}

// Matches `wasp` where the shell would start a command:
// - At the start of a line, or after `&&`, `||`, `;`, `|` or `(`.
// - After any environment variables set for the command, e.g.
//   `DATABASE_URL=... wasp db studio`.
const WASP_COMMAND_REGEX =
  /(?:^|&&|\|\||[;|(])\s*(?:\w+=(?:"[^"]*"|'[^']*'|\S+)\s+)*wasp(?=\s|$|[;)])/m;
