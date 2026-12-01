import { type GetSlowCallState } from "wasp/server/api";
import { slowCallStates } from "./slowCalls";

export const getSlowCallState: GetSlowCallState<{ callId: string }> = (
  req,
  res,
) => {
  res.json({ state: slowCallStates.get(req.params.callId) ?? null });
};
