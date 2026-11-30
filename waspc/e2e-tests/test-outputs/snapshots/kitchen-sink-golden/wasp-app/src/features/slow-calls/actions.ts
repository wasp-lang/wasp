import { type SlowCall } from "wasp/server/operations";
import { sleep } from "wasp/server/utils";
import { setSlowCallState } from "./slowCalls";

type SlowCallArgs = { callId: string; durationMs: number };

export const slowCall: SlowCall<SlowCallArgs, string> = async (
  { callId, durationMs },
  context,
) => {
  setSlowCallState(callId, "running");
  context.signal.addEventListener("abort", () => {
    setSlowCallState(callId, "aborted");
  });

  await sleep(durationMs);

  if (!context.signal.aborted) {
    setSlowCallState(callId, "finished");
  }
  return callId;
};
