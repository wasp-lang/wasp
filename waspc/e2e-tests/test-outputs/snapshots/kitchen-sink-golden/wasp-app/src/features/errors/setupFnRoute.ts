import { type Application } from "express";

export function addErrorRoute(app: Application): void {
  app.get("/errors/setup-fn/plain", () => {
    throw new Error("Thrown in a route added in setupFn");
  });
}
