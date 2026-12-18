export type ToolError = {
  code: ToolErrorCode;
  message: string;
  nextStep?: string;
};

export type ToolErrorCode =
  | "invalid_input"
  | "unauthorized"
  | "forbidden"
  | "not_found"
  | "conflict"
  | "rate_limited"
  | "unknown_outcome"
  | "internal"
  | "error";
