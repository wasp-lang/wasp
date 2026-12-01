import { type SlowCall } from "wasp/server/operations";
import { sleep } from "wasp/server/utils";

type SlowCallArgs = { durationMs: number };

export const slowCall: SlowCall<SlowCallArgs, void> = async ({
  durationMs,
}) => {
  await sleep(durationMs);
};
