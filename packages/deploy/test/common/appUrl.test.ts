import { expect, test } from "vitest";
import { getAppUrl } from "../../src/common/appUrl.js";

test.each([
  ["/", "https://example.com"],
  ["/my-app", "https://example.com/my-app"],
  ["/my-app/", "https://example.com/my-app"],
])("getAppUrl with base directory %s", (clientBaseDir, expected) => {
  expect(getAppUrl("https://example.com", clientBaseDir)).toBe(expected);
});
