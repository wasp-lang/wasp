import { action, api, page, route, type Spec } from "@wasp/spec";

import { slowCall } from "./actions" with { type: "ref" };
import { getSlowCallState } from "./apis" with { type: "ref" };
import { SlowCallsPage } from "./pages/SlowCallsPage" with { type: "ref" };

export const slowCallsSpec: Spec = [
  action(slowCall, { auth: false }),
  api("GET", "/slow-calls/:callId", getSlowCallState, { auth: false }),
  route("SlowCallsRoute", "/slow-calls", page(SlowCallsPage)),
];
