import type { ViteUserConfig } from "vitest/config";

export type TestConfig = NonNullable<ViteUserConfig["test"]>;

// The app's client sends requests to the address of the page. Tests mock the
// server, so they get an address that never resolves (`.invalid` is a reserved
// domain). A request the test didn't mock fails instead of reaching a server
// that happens to run on the machine.
const pageUrl = "http://fake-testing-server.invalid";

const defaultTestConfig = {
  environment: "jsdom",
  include: ["src/**/*.{test,spec}.?(c|m)[jt]s?(x)"],
  environmentOptions: {
    jsdom: { url: pageUrl },
    happyDOM: { url: pageUrl },
  },
} satisfies TestConfig;

/**
 * Returns Vitest's `test` options with the defaults Wasp apps need:
 * - `environment`: `jsdom`
 * - `include`: test files in `src`
 * - `environmentOptions`: a placeholder address for the page and the server
 *
 * Your options override the defaults, only `environmentOptions` is merged
 * instead.
 *
 * @see https://vitest.dev/config/
 */
export function waspTestConfig(userConfig: TestConfig = {}): TestConfig {
  return {
    ...defaultTestConfig,
    ...userConfig,
    environmentOptions: {
      ...defaultTestConfig.environmentOptions,
      ...userConfig.environmentOptions,
    },
  };
}
