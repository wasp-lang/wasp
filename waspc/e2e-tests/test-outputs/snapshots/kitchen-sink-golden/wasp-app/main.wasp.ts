import { app, page, route } from "@wasp/spec";

import { App } from "./src/App" with { type: "ref" };
import { clientSetup } from "./src/clientSetup" with { type: "ref" };
import {
  clientEnvValidationSchema,
  serverEnvValidationSchema,
} from "./src/env" with { type: "ref" };
import { CatchAllPage } from "./src/pages/CatchAllPage" with { type: "ref" };
import { HomePage } from "./src/pages/HomePage" with { type: "ref" };
import {
  serverMiddlewareFn,
  serverSetup,
} from "./src/serverSetup" with { type: "ref" };

import { onClientError } from "./src/features/errors/clientOnError" with { type: "ref" };
import { onServerError } from "./src/features/errors/serverOnError" with { type: "ref" };

import { apisSpec } from "./src/features/apis/apis.wasp";
import { authConfig, authSpec } from "./src/features/auth/auth.wasp";
import { chatSpec, webSocket } from "./src/features/chat/chat.wasp";
import { crudSpec } from "./src/features/crud/crud.wasp";
import { db } from "./src/features/db/db.wasp";
import { errorsSpec } from "./src/features/errors/errors.wasp";
import { jobsSpec } from "./src/features/jobs/jobs.wasp";
import { lazyLoadingSpec } from "./src/features/lazy-loading/lazyLoading.wasp";
import { mcpConfig, mcpSpec } from "./src/features/mcp/mcp.wasp";
import { operationsSpec } from "./src/features/operations/operations.wasp";
import { prerenderSpec } from "./src/features/prerender/prerender.wasp";
import { slowCallsSpec } from "./src/features/slow-calls/slowCalls.wasp";
import { streamingSpec } from "./src/features/streaming/streaming.wasp";
import { rpcTestsSpec } from "./src/rpcTests/rpcTests.wasp";

export default app({
  name: "KitchenSink",
  wasp: { version: "0.27.0" },
  title: "Wasp Kitchen Sink",
  head: [
    "<link rel='manifest' href='/manifest.json' />",
    "<link rel='icon' href='/favicon.ico' />",
  ],
  webSocket,
  auth: authConfig,
  mcp: mcpConfig,
  server: {
    setupFn: serverSetup,
    onError: onServerError,
    middlewareConfigFn: serverMiddlewareFn,
    envValidationSchema: serverEnvValidationSchema,
  },
  client: {
    rootComponent: App,
    setupFn: clientSetup,
    onError: onClientError,
    envValidationSchema: clientEnvValidationSchema,
  },
  db,
  emailSender: {
    provider: "SMTP",
    defaultFrom: {
      email: "kitchen-sink@wasp.sh",
    },
  },
  spec: [
    route("HomeRoute", "/", page(HomePage), { prerender: true }),
    route("CatchAllRoute", "*", page(CatchAllPage)),
    authSpec,
    operationsSpec,
    slowCallsSpec,
    jobsSpec,
    apisSpec,
    errorsSpec,
    crudSpec,
    streamingSpec,
    chatSpec,
    lazyLoadingSpec,
    prerenderSpec,
    rpcTestsSpec,
    mcpSpec,
  ],
});
