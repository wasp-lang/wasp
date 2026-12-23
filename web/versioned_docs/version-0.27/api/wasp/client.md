# wasp/client

Runtime configuration and environment variables of your app's client.

## Enumerations

### HttpMethod {#httpmethod}

The HTTP methods that a [Route](#route) can use. These are the methods of
Wasp's Operations and APIs, except for the `ALL` method that you can declare
an API with.

Use it to describe a [Route](#route), for example when mocking an API with the
`mockApi` helper that [mockServer](client/test.md#mockserver-1) returns.

#### Enumeration Members

##### Delete {#delete}

> **Delete**: `"DELETE"`

##### Get {#get}

> **Get**: `"GET"`

##### Head {#head}

> **Head**: `"HEAD"`

##### Patch {#patch}

> **Patch**: `"PATCH"`

##### Post {#post}

> **Post**: `"POST"`

##### Put {#put}

> **Put**: `"PUT"`

## Type Aliases

### ClientConfig {#clientconfig}

> **ClientConfig** = `object`

The type of the [config](#config) object.

#### Properties

| Property | Type | Description |
| ------ | ------ | ------ |
| <a id="property-apiurl"></a> `apiUrl` | `string` | The URL of your server (the app's backend), without a trailing slash, from the [`REACT_APP_API_URL`](#property-react_app_api_url) env var. |

***

### ClientErrorContext {#clienterrorcontext}

> **ClientErrorContext** = \{ `componentStack?`: `string`; `source`: `"render"`; \} \| \{ `event`: `"error"` \| `"unhandledrejection"`; `source`: `"window"`; \} \| \{ `source`: `"oauthCallback"`; \} \| \{ `source`: `"authForm"`; \} \| \{ `source`: `"optimisticUpdate"`; \}

Where an unexpected client error surfaced.

- `"render"`: While rendering a page or the root component.
  `componentStack` lists the components that led to the error, when React
  provides it.
- `"window"`: In the browser's `error` and `unhandledrejection` events,
  e.g. an error thrown in an event handler or a rejected promise nobody
  caught. `event` is the name of the browser event.
- `"oauthCallback"`: While finishing an OAuth login.
- `"authForm"`: While submitting one of Wasp's Auth UI forms.
- `"optimisticUpdate"`: In the `updateQuery` function of an optimistic
  update.

***

### ClientOnErrorFn {#clientonerrorfn}

> **ClientOnErrorFn** = (`error`, `context`) => `void` \| `Promise`\<`void`\>

The type of the function you pass to the `client.onError` field of the app
spec. Wasp calls it with every unexpected error on the client, after
logging the error to the browser console.

It receives the error and the [ClientErrorContext](#clienterrorcontext) it surfaced in.

- An [`HttpError`](https://wasp.sh/docs/api/wasp/errors#httperror), or the
  error the `api` client throws, is unexpected only with a status of 500 or
  above. A lower status means the server sent the error on purpose.
- A failed Query or Action that your code handles is not unexpected. A
  failed Action that nobody catches arrives as a `"window"` error.
- Wasp calls the function once per error, even if the error surfaces in
  more than one place.
- Render errors arrive even when your own error boundaries catch them.
- Wasp doesn't call the function while prerendering pages.
- If the function throws, Wasp logs that error and keeps running.

#### Parameters

##### error

`unknown`

##### context

[`ClientErrorContext`](#clienterrorcontext)

#### Returns

`void` \| `Promise`\<`void`\>

#### Example

```ts
import type { ClientOnErrorFn } from "wasp/client";

export const onClientError: ClientOnErrorFn = (error, context) => {
  errorTracker.capture(error, { source: context.source });
};
```

#### See

[Handling unexpected errors](https://wasp.sh/docs/advanced/client-customization/client-config#handling-unexpected-errors)

***

### Route {#route}

> **Route** = `object`

An HTTP method and path that identify an endpoint of your server.

#### Example

```ts
import { HttpMethod, type Route } from "wasp/client";

const route: Route = { method: HttpMethod.Get, path: "/foo/bar" };
```

#### Properties

| Property | Type |
| ------ | ------ |
| <a id="property-method"></a> `method` | [`HttpMethod`](#httpmethod) |
| <a id="property-path"></a> `path` | `string` |

## Variables

### config {#config}

> `const` **config**: [`ClientConfig`](#clientconfig)

The client's configuration object.

#### Example

```ts
import { config } from "wasp/client";

console.log(config.apiUrl);
```

#### See

[Accessing the configuration](https://wasp.sh/docs/advanced/accessing-app-config)

***

### env {#env}

> `const` **env**: [`ClientEnv`](#clientenv)

The client's validated environment variables.

It contains the env vars that Wasp defines (like `REACT_APP_API_URL`) and the
ones you validate with the `client.envValidationSchema` field of the app
spec. It leaves out any other env var, even if its name starts with
`REACT_APP_`.

Wasp merges your validation schema with its own and validates
`import.meta.env` with it, both when Vite starts (in development and when
building) and when the client code loads.

Client env vars are embedded into the client code at build time, so anyone
can read them. Never store secrets in them. Their names must start with
`REACT_APP_`.

You can also read `import.meta.env.REACT_APP_SOME_VAR_NAME` directly, but we
don't recommend it: `import.meta.env` isn't validated, and missing env vars
can cause runtime errors.

#### Example

```ts
import { env } from "wasp/client";

// Wasp-defined
const apiUrl = env.REACT_APP_API_URL;

// User-defined
const analyticsId = env.REACT_APP_ANALYTICS_ID;
```

#### See

 - [Client env vars](https://wasp.sh/docs/advanced/env-vars#client-env-vars)
 - [Custom env var validations](https://wasp.sh/docs/advanced/env-vars#custom-env-var-validations)
 - [defineEnvValidationSchema](env.md#defineenvvalidationschema) to define your validation schema.

## Referenced Types

### ClientEnv {#clientenv}

> **ClientEnv** = `object`

The type of [env](#env).

#### See

[Wasp client env vars](https://wasp.sh/docs/advanced/env-vars#wasp-client-env-vars)

#### Indexable

> \[`name`: `string`\]: `unknown`

The env vars from your `client.envValidationSchema`, with the types your
Zod schema outputs.

#### Properties

| Property | Type | Description |
| ------ | ------ | ------ |
| <a id="property-react_app_api_url"></a> `REACT_APP_API_URL` | `string` | The URL of your server, which the client uses to call it. Wasp sets it during development (`wasp dev`). Your deployed app requires it: set it to the URL of your server as the user's browser sees it (with the DNS and proxies considered). |
