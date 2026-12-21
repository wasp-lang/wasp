import {
  mockServer as mockServerAtUrl,
  type MockServerResult,
} from "@wasp/lib-test-utils";
import { config } from "../config.js";

// PUBLIC API
export { renderInContext, WaspTestWrapper } from "@wasp/lib-test-utils";

// PUBLIC API
/**
 * Starts an MSW server for the current test file and returns helpers for
 * mocking Wasp queries and APIs. Mocks are reset after each test.
 *
 * Call it once, at the top level of a test file.
 *
 * @see https://mswjs.io/docs/api/setup-server
 */
export function mockServer(): MockServerResult {
  return mockServerAtUrl(config.apiUrl);
}
