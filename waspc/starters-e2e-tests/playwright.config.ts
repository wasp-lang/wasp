import { defineConfig, devices } from "@playwright/test";
import assert from "node:assert/strict";

const WASP_APP_PATH = process.env.WASP_APP_PATH;
assert(
  WASP_APP_PATH,
  "Environment variable WASP_APP_PATH must be set to the path of the Wasp app to test.",
);
const WASP_APP_RUNNER_CLI_CMD =
  process.env.WASP_APP_RUNNER_CLI_CMD ?? "run-wasp-app";
const WASP_RUN_MODE = process.env.WASP_RUN_MODE ?? "dev";
const WASP_CLI_CMD = process.env.WASP_CLI_CMD ?? "wasp-cli";

/**
 * See https://playwright.dev/docs/test-configuration.
 */
export default defineConfig({
  testDir: "./tests",
  /* Run tests in files in parallel */
  fullyParallel: true,
  /* Fail the build on CI if you accidentally left test.only in the source code. */
  forbidOnly: !!process.env.CI,
  /* Retry on CI only */
  retries: process.env.CI ? 2 : 0,
  /* Opt out of parallel tests on CI. */
  workers: process.env.CI ? 1 : undefined,
  /* Reporter to use. See https://playwright.dev/docs/test-reporters */
  reporter: "list",
  /* Shared settings for all the projects below. See https://playwright.dev/docs/api/class-testoptions. */
  use: {
    /* Base URL to use in actions like `await page.goto('/')`. */
    baseURL: "http://localhost:3000",

    /* Collect trace when retrying the failed test. See https://playwright.dev/docs/trace-viewer */
    trace: "on-first-retry",

    /* If you want to debug what's happening in the browser during the tests, set this to false. */
    headless: true,
  },

  /* Configure projects for major browsers */
  projects: [
    {
      name: "chromium",
      use: { ...devices["Desktop Chrome"] },
    },
    // {
    //   name: "firefox",
    //   use: { ...devices["Desktop Firefox"] },
    // },
    // {
    //   name: "webkit",
    //   use: { ...devices["Desktop Safari"] },
    // },
  ],

  /* Run your local dev server before starting the tests */
  webServer: {
    command: `${WASP_APP_RUNNER_CLI_CMD} ${WASP_RUN_MODE} --path-to-app=${WASP_APP_PATH} --wasp-cli-cmd=${WASP_CLI_CMD}`,
    // Wait for the server to start.
    url: "http://localhost:3000/api/up",
    reuseExistingServer: false,
    timeout: 240 * 1000,
    gracefulShutdown: { signal: "SIGTERM", timeout: 2000 },
  },
});
