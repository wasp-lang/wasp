import { type SlowCall } from "wasp/server/operations";
import { sleep } from "wasp/server/utils";
import { setSlowCallState } from "./slowCalls";

type SlowCallArgs = { callId: string; durationMs: number };

export const slowCall: SlowCall<SlowCallArgs, string> = async ({
  callId,
  durationMs,
}) => {
  setSlowCallState(callId, "running");

  await sleep(durationMs);

  setSlowCallState(callId, "finished");
  return callId;
};
