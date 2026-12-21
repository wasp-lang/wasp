import { type Application, type ErrorRequestHandler } from "express";

const MAX_SEEN_ERRORS = 100;
const seenErrorMessages: string[] = [];

export function addErrorRoutes(app: Application): void {
  app.get("/errors/setup-fn/plain", () => {
    throw new Error("Thrown in a route added in setupFn");
  });
  app.get("/errors/setup-fn/seen", (_req, res) => {
    res.json(seenErrorMessages);
  });
}

export function addErrorHandler(app: Application): void {
  app.use(recordErrorAndPassItOn);
}

const recordErrorAndPassItOn: ErrorRequestHandler = (
  error,
  _req,
  _res,
  next,
) => {
  seenErrorMessages.push(
    error instanceof Error ? error.message : String(error),
  );
  if (seenErrorMessages.length > MAX_SEEN_ERRORS) {
    seenErrorMessages.shift();
  }
  next(error);
};
