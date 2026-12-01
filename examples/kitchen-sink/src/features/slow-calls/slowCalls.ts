export type SlowCallState = "running" | "finished";

// The state of each call, so the e2e tests can check whether the server
// finished it.
export const slowCallStates = new Map<string, SlowCallState>();

export function setSlowCallState(callId: string, state: SlowCallState) {
  slowCallStates.set(callId, state);
}
