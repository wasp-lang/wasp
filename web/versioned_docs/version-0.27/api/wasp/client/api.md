# wasp/client/api

An HTTP client for calling your app's server, including your
[custom APIs](https://wasp.sh/docs/features/apis).

## Variables

### api {#api}

> `const` **api**: [`KyInstance`](#kyinstance)

A [ky](https://github.com/sindresorhus/ky) instance configured for your
app's server.

It automatically prepends your server's URL to the paths you pass, adds the
logged-in user's authentication header, and clears the user's session from
the browser if the server responds with `401`. Since ky is built on `fetch`,
you can also consume streaming responses through `Response.body`.

There is no default timeout, so requests will wait for the server's response
for as long as the browser allows. To give up sooner, pass ky's `timeout`
(per retry), or `totalTimeout` (overall) options, e.g.
`api.get("/foo/bar", { timeout: 5_000 })` (in ms).

Non-2xx responses make ky throw an `HTTPError`, which you can pass through
[handleApiError](#handleapierror).

Unless it's declared with the `"ALL"` method, a custom API gets the default
middleware, including CORS, only on its own HTTP method, not on `OPTIONS`.
Requests to such an API that need a CORS preflight (e.g. with the auth
header or a JSON body) fail unless you also apply the middleware to the path
with an `apiNamespace`.

#### Example

```ts
import { api } from "wasp/client/api";

const data = await api.get("/foo/bar").json();
```

#### See

 - [Using the API from the client](https://wasp.sh/docs/features/apis#using-the-api-from-the-client)
 - [Making sure CORS works](https://wasp.sh/docs/features/apis#making-sure-cors-works)

## Functions

### handleApiError() {#handleapierror}

> **handleApiError**(`error`): `unknown`

Takes an error that the
[`api`](https://wasp.sh/docs/api/wasp/client/api#api) client threw. If the
server answered with an error status that Wasp handles (400 to 599), returns
an HttpError whose `cause` is the error that `api` threw. Otherwise,
returns the error unchanged.

#### Parameters

##### error

`unknown`

The error that `api` threw.

#### Returns

`unknown`

An `HttpError`, or `error` unchanged.

#### Example

```ts
import { api, handleApiError } from "wasp/client/api";

try {
  await api.post("/tasks", { json: { description: "Buy milk" } });
} catch (error) {
  throw handleApiError(error);
}
```

## Referenced Types

### KyInstance {#kyinstance}

A [ky](https://github.com/sindresorhus/ky) instance. Each method's `options`
are ky's request options.

This is a simplified version of ky's `KyInstance` type; see
[ky's docs](https://github.com/sindresorhus/ky#api) for all its members and
options.

#### Methods

##### delete() {#delete}

> **delete**(`url`, `options?`): [`KyResponsePromise`](#kyresponsepromise)

Sends a `DELETE` request.

###### Parameters

###### url

[`KyInput`](#kyinput)

###### options?

`object`

###### Returns

[`KyResponsePromise`](#kyresponsepromise)

##### get() {#get}

> **get**(`url`, `options?`): [`KyResponsePromise`](#kyresponsepromise)

Sends a `GET` request.

###### Parameters

###### url

[`KyInput`](#kyinput)

###### options?

`object`

###### Returns

[`KyResponsePromise`](#kyresponsepromise)

##### head() {#head}

> **head**(`url`, `options?`): [`KyResponsePromise`](#kyresponsepromise)

Sends a `HEAD` request.

###### Parameters

###### url

[`KyInput`](#kyinput)

###### options?

`object`

###### Returns

[`KyResponsePromise`](#kyresponsepromise)

##### patch() {#patch}

> **patch**(`url`, `options?`): [`KyResponsePromise`](#kyresponsepromise)

Sends a `PATCH` request.

###### Parameters

###### url

[`KyInput`](#kyinput)

###### options?

`object`

###### Returns

[`KyResponsePromise`](#kyresponsepromise)

##### post() {#post}

> **post**(`url`, `options?`): [`KyResponsePromise`](#kyresponsepromise)

Sends a `POST` request.

###### Parameters

###### url

[`KyInput`](#kyinput)

###### options?

`object`

###### Returns

[`KyResponsePromise`](#kyresponsepromise)

##### put() {#put}

> **put**(`url`, `options?`): [`KyResponsePromise`](#kyresponsepromise)

Sends a `PUT` request.

###### Parameters

###### url

[`KyInput`](#kyinput)

###### options?

`object`

###### Returns

[`KyResponsePromise`](#kyresponsepromise)

***

### KyResponsePromise {#kyresponsepromise}

The response promise that [ky](https://github.com/sindresorhus/ky) returns.

It's a `Promise<Response>` with `Body` methods added for convenience, so you
can call, for example, `api.get("/foo/bar").json()` directly.

This is a simplified version of ky's `ResponsePromise` type; see
[ky's docs](https://github.com/sindresorhus/ky#api) for all its members.

#### Extends

- `Promise`\<`Response`\>

#### Methods

##### arrayBuffer() {#arraybuffer}

> **arrayBuffer**(): `Promise`\<`ArrayBuffer`\>

Gets the response body as an `ArrayBuffer`.

###### Returns

`Promise`\<`ArrayBuffer`\>

##### blob() {#blob}

> **blob**(): `Promise`\<`Blob`\>

Gets the response body as a `Blob`.

###### Returns

`Promise`\<`Blob`\>

##### formData() {#formdata}

> **formData**(): `Promise`\<`FormData`\>

Gets the response body as `FormData`.

###### Returns

`Promise`\<`FormData`\>

##### json() {#json}

> **json**\<`T`\>(): `Promise`\<`T`\>

Gets the response body as JSON.

###### Type Parameters

###### T {#t}

`T` = `unknown`

###### Returns

`Promise`\<`T`\>

##### text() {#text}

> **text**(): `Promise`\<`string`\>

Gets the response body as text.

###### Returns

`Promise`\<`string`\>

***

### KyInput {#kyinput}

> **KyInput** = `string` \| `URL` \| `Request`

The URL or request to fetch: a path relative to your server's URL (e.g.
`"/foo/bar"`), a `URL`, or a `Request`.
