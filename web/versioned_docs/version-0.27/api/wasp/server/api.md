# wasp/server/api

Types for implementing your app's
[APIs](https://wasp.sh/docs/features/apis) (custom HTTP endpoints).

Wasp generates one generic type per `api` you declare in the Wasp Spec, named
after its implementation function in PascalCase (e.g. `FooBar` for
`fooBar`). It's an [AuthenticatedApi](#authenticatedapi) if the API uses auth, or an
[Api](#api) otherwise. An API uses auth if your app uses auth, unless you set
`auth: false` in its spec.

To make sure Wasp generates the types, add your `api`s to the Wasp Spec
first, and keep `wasp dev` running.

## Placeholder Types

### Api {#api}

> **Api**\<`Entities`, `Params`, `ResBody`, `ReqBody`, `ReqQuery`, `Locals`\> = (`req`, `res`, `context`) => `void`

:::note[Placeholder]
You can't import this name. Wasp generates the real exports from your Wasp Spec, named as the top of this page explains. This entry documents their general type.
:::

The type of an API's implementation, when the API doesn't use auth.

It's the same as [AuthenticatedApi](#authenticatedapi), except that the `context` doesn't
include the `user`.

#### Type Parameters

##### Entities {#entities}

`Entities`

##### Params {#params}

`Params` *extends* `ParamsDictionary` = `ParamsDictionary`

##### ResBody {#resbody}

`ResBody` = `any`

##### ReqBody {#reqbody}

`ReqBody` = `any`

##### ReqQuery {#reqquery}

`ReqQuery` *extends* `ExpressQuery` = `ExpressQuery`

##### Locals {#locals}

`Locals` *extends* `Record`\<`string`, `any`\> = `Record`\<`string`, `any`\>

#### Parameters

##### req

`Request`\<`Params`, `ResBody`, `ReqBody`, `ReqQuery`, `Locals`\>

##### res

`Response`\<`ResBody`, `Locals`\>

##### context

[`ApiContext`](#apicontext)\<`Entities`\>

#### Returns

`void`

***

### AuthenticatedApi {#authenticatedapi}

> **AuthenticatedApi**\<`Entities`, `Params`, `ResBody`, `ReqBody`, `ReqQuery`, `Locals`\> = (`req`, `res`, `context`) => `void`

:::note[Placeholder]
You can't import this name. Wasp generates the real exports from your Wasp Spec, named as the top of this page explains. This entry documents their general type.
:::

The type of an API's Node.js implementation, when the API uses auth.

The generated type (e.g. `FooBar`) takes every type argument except
`Entities`, and they're all optional:
`FooBar<Params, ResBody, ReqBody, ReqQuery, Locals>`.

#### Type Parameters

##### Entities {#entities-2}

`Entities`

The type of
  [`context.entities`](#property-entities-1). The
  generated type fills it in with the Entities from the API's spec.

##### Params {#params-1}

`Params` *extends* `ParamsDictionary` = `ParamsDictionary`

The type of the route params in `req.params`.

##### ResBody {#resbody-1}

`ResBody` = `any`

The type of the response body.

##### ReqBody {#reqbody-1}

`ReqBody` = `any`

The type of the request body in `req.body`.

##### ReqQuery {#reqquery-1}

`ReqQuery` *extends* `ExpressQuery` = `ExpressQuery`

The type of the query string params in `req.query`.

##### Locals {#locals-1}

`Locals` *extends* `Record`\<`string`, `any`\> = `Record`\<`string`, `any`\>

The type of `res.locals`.

#### Parameters

##### req

`Request`\<`Params`, `ResBody`, `ReqBody`, `ReqQuery`, `Locals`\>

The Express `Request` object.

##### res

`Response`\<`ResBody`, `Locals`\>

The Express `Response` object. Use it to send the response.

##### context

[`AuthenticatedApiContext`](#authenticatedapicontext)\<`Entities`\>

An additional context object Wasp injects into the API.

#### Returns

`void`

#### Examples

A basic implementation:

```ts
import type { FooBar } from "wasp/server/api";

export const fooBar: FooBar = (req, res, context) => {
  // Example of modifying headers to override Wasp default CORS middleware.
  res.set("Access-Control-Allow-Origin", "*");
  res.json({
    msg: `Hello, ${context.user ? "registered user" : "stranger"}!`,
  });
};
```

Typing the params and the response of an API declared as
`api("GET", "/foo/bar/:email", fooBar)`:

```ts
import type { FooBar } from "wasp/server/api";

export const fooBar: FooBar<
  { email: string }, // params
  { answer: number } // response
> = (req, res, _context) => {
  console.log(req.params.email);
  res.json({ answer: 42 });
};
```

Using Entities, with `entities: ["Task"]` in the API's spec:

```ts
import type { FooBar } from "wasp/server/api";

export const fooBar: FooBar = async (req, res, context) => {
  res.json({ count: await context.entities.Task.count() });
};
```

#### See

[Defining the API's Node.js implementation](https://wasp.sh/docs/features/apis#defining-the-apis-nodejs-implementation)

## Referenced Types

### ApiContext {#apicontext}

> **ApiContext**\<`Entities`\> = `object`

The `context` Wasp passes to the implementation of an API that doesn't use
auth.

#### Type Parameters

##### Entities {#entities-1}

`Entities`

#### Properties

| Property | Type | Description |
| ------ | ------ | ------ |
| <a id="property-entities"></a> `entities` | `Entities` | The same as [`entities`](#property-entities-1) in an API that uses auth. |

***

### AuthenticatedApiContext {#authenticatedapicontext}

> **AuthenticatedApiContext**\<`Entities`\> = `object`

The `context` Wasp passes to the implementation of an API that uses auth.

#### Type Parameters

##### Entities {#entities-3}

`Entities`

#### Properties

| Property | Type | Description |
| ------ | ------ | ------ |
| <a id="property-entities-1"></a> `entities` | `Entities` | The Prisma API for each Entity in the API's spec, keyed by the Entity's name. For example, `context.entities.Task` exposes `prisma.task` from [Prisma's CRUD API](https://www.prisma.io/docs/orm/v6/prisma-client/queries/crud). **See** [Using Entities in APIs](https://wasp.sh/docs/features/apis#using-entities-in-apis) |
| <a id="property-user"></a> `user` | [`AuthUser`](../auth.md#authuser) \| `null` | The logged-in user, or `null` if the request has no `Authorization` header. Check it with `if (!context.user)`. Requests with an invalid session get an error response before reaching your API. **See** [Using the `context.user` object](https://wasp.sh/docs/features/auth/overview#using-the-contextuser-object) |
