# wasp/server

Server-side APIs you can use in your Operations, APIs, Jobs, and server
setup code.

You can only import `wasp/server` in server code.

## Type Aliases

### DbSeedFn {#dbseedfn}

> **DbSeedFn** = (`prisma`) => `Promise`\<`void`\>

The type of a seed function you list in the `db.seeds` field of the app
spec.

A seed function is an async function that receives the [prisma](#prisma)
client and uses it to populate the database with some initial data. Since
it's server code, it can import other server code, e.g. your Actions.

Run seed functions with `wasp db seed` (or `wasp db seed <seed-name>`).

#### Parameters

##### prisma

[`PrismaClient`](#prismaclient)

#### Returns

`Promise`\<`void`\>

#### Example

```ts
import type { DbSeedFn } from "wasp/server";

export const devSeedSimple: DbSeedFn = async (prisma) => {
  await prisma.task.create({
    data: { description: "Chase the cat", isDone: false },
  });
};
```

#### See

[Seeding the database](https://wasp.sh/docs/features/data/databases#seeding-the-database)

***

### MiddlewareConfigFn {#middlewareconfigfn}

> **MiddlewareConfigFn** = (`middlewareConfig`) => [`MiddlewareConfig`](#middlewareconfig)

The type of a function that customizes Express middleware. You can pass it
to:

- The `server.middlewareConfigFn` field of the app spec, to customize the
  global middleware of all Operations and APIs.
- The `middlewareConfigFn` option of an `api`, to customize the middleware
  of a single API.
- The `middlewareConfigFn` option of an `apiNamespace`, to customize the
  middleware of all APIs under a path.

It receives the current middleware config, a `Map` from middleware names to
Express `RequestHandler`s, and returns the new one. You can add, replace, or
delete entries.

The default global entries are `"helmet"`, `"cors"`, `"logger"`,
`"express.json"`, `"express.urlencoded"`, and `"cookieParser"`.

Treat modifications to global middleware with extreme care, as they affect
all Operations and APIs. If you're unsure, use one of the other two options.

#### Parameters

##### middlewareConfig

[`MiddlewareConfig`](#middlewareconfig)

#### Returns

[`MiddlewareConfig`](#middlewareconfig)

#### Example

```ts
import cors from "cors";
import { config, type MiddlewareConfigFn } from "wasp/server";

export const serverMiddlewareFn: MiddlewareConfigFn = (middlewareConfig) => {
  // Example of adding extra domains to CORS.
  middlewareConfig.set(
    "cors",
    cors({
      origin: [
        ...config.allowedCORSOrigins,
        "https://example1.com",
        "https://example2.com",
      ],
    }),
  );
  return middlewareConfig;
};
```

#### See

[Middleware](https://wasp.sh/docs/advanced/server-customization/middleware)

***

### PrismaClient {#prismaclient}

> **PrismaClient** = `object`

The type of [prisma](#prisma).

It's the type of the Prisma Client that Prisma generates from your Prisma
schema (or, if you customize it with `db.prismaSetupFn`, the type of the
client your function returns). It has one property per model, named after
the model in camelCase (e.g. `prisma.task` for the `Task` model), plus
Prisma's `$`-prefixed methods like `$transaction` and `$queryRaw`.

Since it depends on your app's schema, this page only shows the minimal
structure every Prisma Client has. See the
[Prisma Client API reference](https://www.prisma.io/docs/orm/v6/reference/prisma-client-reference)
for the rest.

If your schema has no models, Prisma doesn't generate a client, and this
type (and [prisma](#prisma)) is `null`.

#### Methods

##### $connect() {#connect}

> **$connect**(): `Promise`\<`void`\>

Connects to the database.

###### Returns

`Promise`\<`void`\>

##### $disconnect() {#disconnect}

> **$disconnect**(): `Promise`\<`void`\>

Disconnects from the database.

###### Returns

`Promise`\<`void`\>

***

### ServerErrorContext {#servererrorcontext}

> **ServerErrorContext** = \{ `source`: `"request"`; \} \| \{ `jobName`: `string`; `source`: `"job"`; \} \| \{ `source`: `"jobExecutor"`; \} \| \{ `source`: `"webSocket"`; \} \| \{ `source`: `"oauth"`; \} \| \{ `source`: `"authEmail"`; \} \| \{ `source`: `"startup"`; \} \| \{ `source`: `"dbSeed"`; \} \| \{ `event`: `"uncaughtException"` \| `"unhandledRejection"`; `source`: `"process"`; \}

Where an unexpected server error happened.

- `"request"`: While handling a request to an Operation, API, or auth
  route, or to a route you add in `server.setupFn`.
- `"job"`: In a Job. `jobName` is the name of the Job.
- `"jobExecutor"`: In pg-boss, which runs your Jobs, outside of any one Job,
  e.g. when it loses its database connection.
- `"webSocket"`: While authenticating a WebSocket connection. Errors in your
  WebSocket event listeners are `"process"` errors.
- `"oauth"`: During an OAuth login.
- `"authEmail"`: While sending an auth email, e.g. to verify an email
  address or reset a password. Wasp sends these after it answers the
  request.
- `"startup"`: While starting the server, after your code has loaded, e.g.
  in `server.setupFn`, while setting up your Jobs, or when the server can't
  listen on its port.
- `"dbSeed"`: In a database seed function, when running `wasp db seed`.
- `"process"`: Anywhere else in the server, as an uncaught error or an
  unhandled promise rejection, e.g. in a timer or while your code loads.
  `event` is the name of the Node.js process event.

***

### ServerOnErrorFn {#serveronerrorfn}

> **ServerOnErrorFn** = (`error`, `context`) => `void` \| `Promise`\<`void`\>

The type of the function you pass to the `server.onError` field of the app
spec. Wasp calls it with every unexpected error on the server, after
logging the error.

It receives the error and the [ServerErrorContext](#servererrorcontext) it happened in.

- An [`HttpError`](https://wasp.sh/docs/api/wasp/errors#httperror) you
  throw while handling a request is unexpected only with a status of 500
  or above. A lower status means you sent the error on purpose.
- The function can be async. Wasp waits for it only when the server exits
  because of the error, and for at most 5 seconds. The server exits after
  a `"startup"` or `"dbSeed"` error, and after a `"process"` error whose
  `event` is `uncaughtException`.
- If the function throws, Wasp logs that error and keeps running.

#### Parameters

##### error

`unknown`

##### context

[`ServerErrorContext`](#servererrorcontext)

#### Returns

`void` \| `Promise`\<`void`\>

#### Example

```ts
import type { ServerOnErrorFn } from "wasp/server";

export const onServerError: ServerOnErrorFn = (error, context) => {
  errorTracker.capture(error, { source: context.source });
};
```

#### See

[Handling unexpected errors](https://wasp.sh/docs/advanced/server-customization/server-config#handling-unexpected-errors)

***

### ServerSetupFn {#serversetupfn}

> **ServerSetupFn** = (`context`) => `Promise`\<`void`\>

The type of the function you pass to the `server.setupFn` field of the app
spec. Wasp runs it on server start, before the server starts listening for
requests.

It receives an object with:

- `app`: The Express `Application`. Use it to add custom routes. To change
  the middleware of Operations and APIs, use [MiddlewareConfigFn](#middlewareconfigfn).
- `server`: The Node.js `http.Server`.

You can also use the function to store values for later use, e.g. a resource
your Operations read.

#### Parameters

##### context

[`ServerSetupFnContext`](#serversetupfncontext)

#### Returns

`Promise`\<`void`\>

#### Example

Adding a custom route:

```ts
import type { Application } from "express";
import type { ServerSetupFn } from "wasp/server";

export const mySetupFunction: ServerSetupFn = async ({ app }) => {
  addCustomRoute(app);
};

function addCustomRoute(app: Application) {
  app.get("/customRoute", (_req, res) => {
    res.send("I am a custom route");
  });
}
```

#### See

 - [Server config](https://wasp.sh/docs/advanced/server-customization/server-config)
 - [Storing some values for later use](https://wasp.sh/docs/advanced/server-customization/server-config#storing-some-values-for-later-use)

## Variables

### config {#config}

> `const` **config**: [`ServerConfig`](#serverconfig)

The server's configuration, which Wasp computes from the
[environment variables](#env).

#### Example

```ts
import { config } from "wasp/server";

console.log(config.frontendUrl);
```

#### See

[Accessing the configuration](https://wasp.sh/docs/advanced/accessing-app-config)

***

### env {#env}

> `const` **env**: [`ServerEnv`](#serverenv)

The validated server environment variables.

Wasp validates `process.env` on server start against its own validation
schema, merged with the one you define in the `server.envValidationSchema`
field of the app spec. If validation fails, the server doesn't start.

`env` contains both **Wasp-defined** env vars (described in
[ServerEnv](#serverenv)) and **user-defined** env vars (the fields of your
validation schema, with the types your schema outputs). It leaves out any
other env var.

You can use `process.env.SOME_SECRET` directly in your code, but we don't
recommend it, since `process.env` isn't validated and missing env vars can
cause runtime errors.

#### Example

```ts
import { env } from "wasp/server";

// Wasp-defined
const serverUrl = env.WASP_SERVER_URL;

// User-defined
const stripeApiKey = env.STRIPE_API_KEY;
```

#### See

 - [Server env vars](https://wasp.sh/docs/advanced/env-vars#server-env-vars)
 - [Custom env var validations](https://wasp.sh/docs/advanced/env-vars#custom-env-var-validations)
 - [defineEnvValidationSchema](env.md#defineenvvalidationschema) to define your validation schema.

***

### prisma {#prisma}

> `const` **prisma**: [`PrismaClient`](#prismaclient)

The [Prisma Client](https://www.prisma.io/docs/orm/v6/prisma-client/setup-and-configuration/introduction) instance
Wasp uses to access the database, e.g. for the `entities` in your Operations'
`context`.

We recommend sticking with the Wasp-provided mechanisms, and only using the
Prisma Client directly if you need a feature Wasp doesn't provide.

#### Example

```ts
import { prisma } from "wasp/server";

await prisma.task.create({
  data: { description: "Read the Entities doc", isDone: true },
});
```

#### See

 - [Using Entities directly](https://wasp.sh/docs/features/data/entities#using-entities-directly)
 - [Customising the Prisma Client](https://wasp.sh/docs/features/data/databases#customising-the-prisma-client)

## Referenced Types

### MiddlewareConfig {#middlewareconfig}

> **MiddlewareConfig** = `Map`\<`string`, `RequestHandler`\>

***

### ServerConfig {#serverconfig}

> **ServerConfig** = `object`

The type of [config](#config).

#### Properties

| Property | Type | Description |
| ------ | ------ | ------ |
| <a id="property-allowedcorsorigins"></a> `allowedCORSOrigins` | (`string` \| `RegExp`)[] | The origins the default CORS middleware allows. In development, it allows every origin. In production, it only allows the origin of [`frontendUrl`](#property-frontendurl). **See** [Middleware](https://wasp.sh/docs/advanced/server-customization/middleware) |
| <a id="property-auth"></a> `auth?` | `object` | Auth settings. Only present if your app uses [auth](https://wasp.sh/docs/features/auth/overview). |
| `auth.jwtSecret` | `string` | The secret for signing tokens, from the `JWT_SECRET` env var. |
| <a id="property-databaseurl"></a> `databaseUrl` | `string` | The URL of the database, from the `DATABASE_URL` env var. |
| <a id="property-env"></a> `env` | `"development"` \| `"production"` | The environment the server runs in, from the `NODE_ENV` env var. |
| <a id="property-frontendurl"></a> `frontendUrl` | `string` | The URL of your app's client, without a trailing slash, from the `WASP_WEB_CLIENT_URL` env var. |
| <a id="property-isdevelopment"></a> `isDevelopment` | `boolean` | Whether the server runs in development (`wasp dev`). |
| <a id="property-port"></a> `port` | `number` | The port the server listens on, from the `PORT` env var. |
| <a id="property-serverurl"></a> `serverUrl` | `string` | The URL of your app's server, without a trailing slash, from the `WASP_SERVER_URL` env var. |

***

### ServerEnv {#serverenv}

> **ServerEnv** = `object`

The Wasp-defined env vars in [env](#env).

Wasp only includes the env vars of the features your app uses (e.g. the
`SMTP_*` ones only if you use the SMTP email sender).

#### See

[Wasp server env vars](https://wasp.sh/docs/advanced/env-vars#wasp-server-env-vars)

#### Properties

| Property | Type | Description |
| ------ | ------ | ------ |
| <a id="property-database_url"></a> `DATABASE_URL` | `string` | The URL of the database you want your app to use. |
| <a id="property-discord_client_id"></a> `DISCORD_CLIENT_ID?` | `string` | The Discord OAuth client ID. Only present if you use Discord auth. |
| <a id="property-discord_client_secret"></a> `DISCORD_CLIENT_SECRET?` | `string` | The Discord OAuth client secret. Only present if you use Discord auth. |
| <a id="property-github_client_id"></a> `GITHUB_CLIENT_ID?` | `string` | The GitHub OAuth client ID. Only present if you use GitHub auth. |
| <a id="property-github_client_secret"></a> `GITHUB_CLIENT_SECRET?` | `string` | The GitHub OAuth client secret. Only present if you use GitHub auth. |
| <a id="property-google_client_id"></a> `GOOGLE_CLIENT_ID?` | `string` | The Google OAuth client ID. Only present if you use Google auth. |
| <a id="property-google_client_secret"></a> `GOOGLE_CLIENT_SECRET?` | `string` | The Google OAuth client secret. Only present if you use Google auth. |
| <a id="property-jwt_secret"></a> `JWT_SECRET?` | `string` | A random string of at least 32 characters, used to generate secure tokens. Only present if your app uses auth. Defaults to `DEVJWTSECRET` in development. |
| <a id="property-keycloak_client_id"></a> `KEYCLOAK_CLIENT_ID?` | `string` | The Keycloak OAuth client ID. Only present if you use Keycloak auth. |
| <a id="property-keycloak_client_secret"></a> `KEYCLOAK_CLIENT_SECRET?` | `string` | The Keycloak OAuth client secret. Only present if you use Keycloak auth. |
| <a id="property-keycloak_realm_url"></a> `KEYCLOAK_REALM_URL?` | `string` | The URL of the Keycloak realm. Only present if you use Keycloak auth. |
| <a id="property-mailgun_api_key"></a> `MAILGUN_API_KEY?` | `string` | The Mailgun API key. Only present if you use the Mailgun email sender. |
| <a id="property-mailgun_api_url"></a> `MAILGUN_API_URL?` | `string` | The Mailgun API URL. Only present if you use the Mailgun email sender and set it. Useful if you want to use the EU API endpoint (`https://api.eu.mailgun.net`). |
| <a id="property-mailgun_domain"></a> `MAILGUN_DOMAIN?` | `string` | The Mailgun domain. Only present if you use the Mailgun email sender. |
| <a id="property-mcp_secret"></a> `MCP_SECRET?` | `string` | A random string of at least 32 characters, used to sign and encrypt MCP OAuth codes and tokens. Only present if your app has an [MCP server](https://wasp.sh/docs/advanced/mcp). Has a default value in development. |
| <a id="property-microsoft_client_id"></a> `MICROSOFT_CLIENT_ID?` | `string` | The Microsoft OAuth client ID. Only present if you use Microsoft auth. |
| <a id="property-microsoft_client_secret"></a> `MICROSOFT_CLIENT_SECRET?` | `string` | The Microsoft OAuth client secret. Only present if you use Microsoft auth. |
| <a id="property-microsoft_tenant_id"></a> `MICROSOFT_TENANT_ID?` | `string` | The Microsoft tenant ID. Only present if you use Microsoft auth. |
| <a id="property-node_env"></a> `NODE_ENV` | `"development"` \| `"production"` | The environment the server runs in. **Default** `"development"` |
| <a id="property-pg_boss_new_options"></a> `PG_BOSS_NEW_OPTIONS?` | `string` | Custom config for PgBoss, as a [JSON env var](https://wasp.sh/docs/advanced/env-vars#json-env-vars). **See** [Customizing PgBoss](https://wasp.sh/docs/features/jobs#pg_boss_new_options) |
| <a id="property-port-1"></a> `PORT` | `number` | The port the server listens on for requests. Wasp sets this in development, but your deployed app requires it. |
| <a id="property-resend_api_key"></a> `RESEND_API_KEY?` | `string` | The Resend API key. Only present if you use the Resend email sender. |
| <a id="property-sendgrid_api_key"></a> `SENDGRID_API_KEY?` | `string` | The SendGrid API key. Only present if you use the SendGrid email sender. |
| <a id="property-skip_email_verification_in_dev"></a> `SKIP_EMAIL_VERIFICATION_IN_DEV` | `boolean` | If `true`, Wasp automatically sets user emails as verified in development. Set it to the string `"true"` or `"false"`. **Default** `false` |
| <a id="property-slack_client_id"></a> `SLACK_CLIENT_ID?` | `string` | The Slack OAuth client ID. Only present if you use Slack auth. |
| <a id="property-slack_client_secret"></a> `SLACK_CLIENT_SECRET?` | `string` | The Slack OAuth client secret. Only present if you use Slack auth. |
| <a id="property-smtp_host"></a> `SMTP_HOST?` | `string` | The SMTP server host. Only present if you use the SMTP email sender. |
| <a id="property-smtp_password"></a> `SMTP_PASSWORD?` | `string` | The SMTP server password. Only present if you use the SMTP email sender. |
| <a id="property-smtp_port"></a> `SMTP_PORT?` | `number` | The SMTP server port. Only present if you use the SMTP email sender. |
| <a id="property-smtp_username"></a> `SMTP_USERNAME?` | `string` | The SMTP server username. Only present if you use the SMTP email sender. |
| <a id="property-wasp_server_url"></a> `WASP_SERVER_URL` | `string` | The URL of your app's server. The server uses it in various features, e.g. to redirect users when logging in with OAuth providers like Google or GitHub. Wasp sets this in development, but your deployed app requires it. |
| <a id="property-wasp_web_client_url"></a> `WASP_WEB_CLIENT_URL` | `string` | The URL of your app's client. The server uses it in various features, e.g. linking to your app in emails. Wasp sets this in development, but your deployed app requires it. |

***

### ServerSetupFnContext {#serversetupfncontext}

> **ServerSetupFnContext** = `object`

#### Properties

| Property | Type |
| ------ | ------ |
| <a id="property-app"></a> `app` | `Application` |
| <a id="property-server"></a> `server` | `Server` |
