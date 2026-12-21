import { describe, expect, test } from "vitest";
import { getClientEnvAsDotEnv } from "../../src/common/clientEnv.js";

describe("getClientEnvAsDotEnv", () => {
  test("only takes client env vars", () => {
    expect(
      getClientEnvAsDotEnv({ REACT_APP_A: "1", SECRET: "2", REACT_APP_B: "" }),
    ).toBe("REACT_APP_A='1'\nREACT_APP_B=''");
  });

  test("picks quotes that aren't in the value", () => {
    expect(getClientEnvAsDotEnv({ REACT_APP_A: `it's` })).toBe(
      "REACT_APP_A=`it's`",
    );
    expect(() => getClientEnvAsDotEnv({ REACT_APP_A: "'\"`" })).toThrow(
      "REACT_APP_A",
    );
  });

  test("returns null without client env vars", () => {
    expect(getClientEnvAsDotEnv({ SECRET: "2" })).toBeNull();
  });
});
