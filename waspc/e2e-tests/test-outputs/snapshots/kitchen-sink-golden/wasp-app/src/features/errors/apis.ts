import { HttpError } from "wasp/errors";
import {
  type ThrowErrorAfterResponseStarted,
  type ThrowExpectedHttpError,
  type ThrowPlainError,
  type ThrowUnexpectedHttpError,
} from "wasp/server/api";

export const throwPlainError: ThrowPlainError = async () => {
  throw new Error("Internal detail that must not reach the client");
};

export const throwExpectedHttpError: ThrowExpectedHttpError = async () => {
  throw new HttpError(418, "I'm a teapot", {
    data: { reason: "short and stout" },
    headers: { "Content-Type": "application/vnd.teapot+json" },
  });
};

export const throwUnexpectedHttpError: ThrowUnexpectedHttpError = async () => {
  throw new HttpError(503, "Payments are unavailable", {
    cause: new Error("Payment provider timed out"),
  });
};

export const throwErrorAfterResponseStarted: ThrowErrorAfterResponseStarted =
  async (req, res) => {
    res.write("Partial response");
    throw new Error(`Thrown after the response started: ${req.query.id}`);
  };
