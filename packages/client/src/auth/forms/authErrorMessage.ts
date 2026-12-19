import type { ErrorMessage } from "@wasp/auth/browser";
import { getErrorMessage, HttpError } from "@wasp/sdk-core";
import { reportClientError } from "../../errors.js";

export function getAuthErrorMessage(error: unknown): ErrorMessage {
  reportClientError(error, { source: "authForm" });
  if (error instanceof HttpError) {
    // Auth endpoints put the details in the error's data, e.g. `{ message }`.
    const description =
      typeof error.data?.message === "string" ? error.data.message : undefined;
    return { title: error.message, description };
  }
  return { title: getErrorMessage(error) };
}
