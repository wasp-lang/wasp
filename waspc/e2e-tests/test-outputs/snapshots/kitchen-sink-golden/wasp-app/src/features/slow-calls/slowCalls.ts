export type SlowCallState = "running" | "finished";

const MAX_TRACKED_CALLS = 100;

// The state of each call, so the e2e tests can check whether the server
// finished it.
export const slowCallStates = new Map<string, SlowCallState>();

export function setSlowCallState(callId: string, state: SlowCallState) {
  slowCallStates.set(callId, state);
  if (slowCallStates.size > MAX_TRACKED_CALLS) {
    const oldestCallId = slowCallStates.keys().next().value!;
    slowCallStates.delete(oldestCallId);
  }
}
