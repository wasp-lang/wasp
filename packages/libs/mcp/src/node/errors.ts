import type { CallToolResult } from "@modelcontextprotocol/server";
import { HttpError } from "@wasp/lib-sdk-core";
import type { ToolError } from "../types";

export class McpToolError extends Error {
  constructor(
    public readonly code: string,
    message: string,
    public readonly nextStep?: string,
  ) {
    super(message);
    this.name = "McpToolError";
  }
}

export function toToolErrorResult(error: ToolError): CallToolResult {
  const suffix = error.nextStep ? ` ${error.nextStep}` : "";
  return {
    isError: true,
    content: [
      { type: "text", text: `${error.code}: ${error.message}${suffix}` },
    ],
  };
}

export function normalizeToolError(error: unknown): ToolError {
  if (error instanceof McpToolError) {
    return {
      code: error.code,
      message: error.message,
      nextStep: error.nextStep,
    };
  }
  if (isZodErrorLike(error)) {
    const summary = error.issues
      .map(
        (issue) =>
          `${issue.path.length > 0 ? issue.path.join(".") : "input"}: ${issue.message}`,
      )
      .join(", ");
    return {
      code: "invalid_input",
      message: `Invalid input. ${summary}`,
      nextStep: "Fix the listed fields and call the tool again.",
    };
  }
  if (isClientHttpError(error)) {
    return {
      code:
        readStringField(error.data, "code") ??
        getHttpErrorCode(error.statusCode),
      message: error.message,
      nextStep: readStringField(error.data, "nextStep"),
    };
  }
  console.error(error);
  return {
    code: "internal",
    message: "Something went wrong on the server.",
    nextStep: "Try again. If it keeps failing, tell the user.",
  };
}

type HttpErrorLike = {
  statusCode: number;
  message: string;
  data?: unknown;
};

function isClientHttpError(error: unknown): error is HttpErrorLike {
  if (error instanceof HttpError) {
    return error.statusCode < 500;
  }
  return (
    error instanceof Error &&
    "statusCode" in error &&
    typeof error.statusCode === "number" &&
    error.statusCode < 500
  );
}

function getHttpErrorCode(statusCode: number): string {
  const codeByStatus: Record<number, string> = {
    400: "invalid_input",
    401: "unauthorized",
    403: "forbidden",
    404: "not_found",
    409: "conflict",
    422: "invalid_input",
    429: "rate_limited",
  };
  return codeByStatus[statusCode] ?? "error";
}

type ZodErrorLike = {
  name: string;
  issues: { path: PropertyKey[]; message: string }[];
};

function isZodErrorLike(error: unknown): error is ZodErrorLike {
  return (
    typeof error === "object" &&
    error !== null &&
    "name" in error &&
    error.name === "ZodError" &&
    "issues" in error &&
    Array.isArray(error.issues)
  );
}

function readStringField(data: unknown, key: string): string | undefined {
  if (typeof data !== "object" || data === null || !(key in data)) {
    return undefined;
  }
  const value = (data as Record<string, unknown>)[key];
  return typeof value === "string" ? value : undefined;
}
