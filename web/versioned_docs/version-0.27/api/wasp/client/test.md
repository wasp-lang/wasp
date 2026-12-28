# wasp/client/test

Helpers for [testing](https://wasp.sh/docs/advanced/testing) your client code
with [Vitest](https://vitest.dev/) and
[React Testing Library](https://testing-library.com/docs/react-testing-library/intro/).
The helper for configuring Vitest is in [`wasp/test`](../test.md).

## Functions

### mockServer() {#mockserver-1}

> **mockServer**(): [`MockServer`](#mockserver)

Sets up a mock server for the current test file, and returns helpers for
mocking your Queries and APIs.

Call it once, at the top level of each test file that uses the helpers, not
inside a test case. It starts an [MSW](https://mswjs.io/) server before the
file's tests, resets the mocks after each test, and closes the server after
the file's tests.

#### Returns

[`MockServer`](#mockserver)

#### Example

```tsx
import { screen } from "@testing-library/react";
import { expect, test } from "vitest";
import { HttpMethod } from "wasp/client";
import { getTasks } from "wasp/client/operations";
import { mockServer, renderInContext } from "wasp/client/test";
import { TaskList } from "./TaskList";

const { mockQuery, mockApi } = mockServer();

test("shows the tasks", async () => {
  mockQuery(getTasks, [
    { id: 1, description: "Buy milk", isDone: true, userId: 1 },
  ]);
  mockApi({ method: HttpMethod.Get, path: "/stats" }, { doneTasks: 3 });

  renderInContext(<TaskList />);

  await screen.findByText("Buy milk");
  expect(screen.getByRole("checkbox")).toBeChecked();
});
```

***

### renderInContext() {#renderincontext}

> **renderInContext**(`ui`, `options?`): [`RenderResult`](#renderresult)

Renders a React element inside the providers that Wasp's client code needs:
_react-query_'s `QueryClientProvider` and React Router's `BrowserRouter`.

Use it instead of Testing Library's `render` in your component tests, so your
components can use `useQuery`, `useAction`, and links. Each call gets its own
query client, so tests don't share cached data.

It wraps the element in [WaspTestWrapper](#wasptestwrapper).

#### Parameters

##### ui

`ReactElement`

##### options?

[`RenderOptions`](#renderoptions)

#### Returns

[`RenderResult`](#renderresult)

#### Example

```tsx
import { screen } from "@testing-library/react";
import { expect, test } from "vitest";
import { renderInContext } from "wasp/client/test";
import { TasksHeader } from "./TasksHeader";

test("links back home", () => {
  renderInContext(<TasksHeader />);

  expect(screen.getByRole("link", { name: "Back home" })).toBeInTheDocument();
});
```

## Components

### \<WaspTestWrapper\> {#wasptestwrapper}

> **WaspTestWrapper**(`props`): `ReactNode`

Wraps its children in the same providers as [renderInContext](#renderincontext). Pass it
as the
[`wrapper`](https://testing-library.com/docs/react-testing-library/api#wrapper)
option when you call Testing Library's `render` or `renderHook` yourself.

#### Parameters

##### props

<div className="api-nested">

###### children

`ReactNode`

</div>

#### Returns

`ReactNode`

#### Example

```tsx
import { renderHook } from "@testing-library/react";
import { WaspTestWrapper } from "wasp/client/test";
import { useTaskCount } from "./useTaskCount";

const { result } = renderHook(() => useTaskCount(), {
  wrapper: WaspTestWrapper,
});
```

## Referenced Types

### MockApi {#mockapi}

> **MockApi** = (`route`, `mockData`) => `void`

Mocks the response of one of your app's
[custom APIs](https://wasp.sh/docs/features/apis).

#### Parameters

##### route

[`Route`](../client.md#route)

The HTTP method and path of the API.

##### mockData

`unknown`

The data the API should respond with, as JSON.

#### Returns

`void`

***

### MockQuery {#mockquery}

> **MockQuery** = \<`Input`, `Output`, `MockOutput`\>(`query`, `mockData`) => `void`

Mocks the result of a Wasp Query.

Wasp registers an [MSW](https://mswjs.io/) request handler that responds to
all of the Query's requests with `mockData`, whatever their input.

#### Type Parameters

##### Input {#__typeinput}

`Input`

##### Output {#__typeoutput}

`Output`

##### MockOutput {#__typemockoutput}

`MockOutput` *extends* `Output`

#### Parameters

##### query

[`Query`](operations.md#query)\<`Input`, `Output`\>

The Query to mock: one from `wasp/client/operations`, or
[getMe](auth.md#getme).

##### mockData

`MockOutput`

The data the Query should return. It must match the Query's
output type.

#### Returns

`void`

***

### MockServer {#mockserver}

> **MockServer** = `object`

The helpers that [mockServer](#mockserver-1) returns.

#### Properties

| Property | Type | Description |
| ------ | ------ | ------ |
| <a id="property-mockapi"></a> `mockApi` | [`MockApi`](#mockapi) | - |
| <a id="property-mockquery"></a> `mockQuery` | [`MockQuery`](#mockquery) | - |
| <a id="property-server"></a> `server` | [`SetupServer`](#setupserver) | The underlying [MSW](https://mswjs.io/) server, for mocking requests that `mockQuery` and `mockApi` don't cover. |

***

### RenderOptions {#renderoptions}

> **RenderOptions** = `object`

The options of React Testing Library's
[`render`](https://testing-library.com/docs/react-testing-library/api#render-options)
function, except `wrapper`.

This is a simplified version of Testing Library's `RenderOptions` type; see
its docs for all the options.

#### Properties

| Property | Type | Description |
| ------ | ------ | ------ |
| <a id="property-baseelement"></a> `baseElement?` | `HTMLElement` | The element the queries are bound to. Defaults to `container` if you specify it, or to `document.body` otherwise. |
| <a id="property-container"></a> `container?` | `HTMLElement` | The DOM element to render into. Defaults to a new `div` in `baseElement`. |
| <a id="property-hydrate"></a> `hydrate?` | `boolean` | Whether to hydrate the `container` instead of rendering into it. |

***

### RenderResult {#renderresult}

> **RenderResult** = `object`

The result of React Testing Library's
[`render`](https://testing-library.com/docs/react-testing-library/api#render-result)
function.

This is a simplified version of Testing Library's `RenderResult` type; it
also contains all of Testing Library's queries (like `getByText`), bound to
`baseElement`.

#### Properties

| Property | Type | Description |
| ------ | ------ | ------ |
| <a id="property-baseelement-1"></a> `baseElement` | `HTMLElement` | The element the queries are bound to. |
| <a id="property-container-1"></a> `container` | `HTMLElement` | The DOM element your component was rendered into. |

#### Methods

##### asFragment() {#asfragment}

> **asFragment**(): `DocumentFragment`

Returns a `DocumentFragment` of the rendered component.

###### Returns

`DocumentFragment`

##### rerender() {#rerender}

> **rerender**(`ui`): `void`

Renders a new element into the same container, e.g. to update props.

###### Parameters

###### ui

`ReactElement`

###### Returns

`void`

##### unmount() {#unmount}

> **unmount**(): `void`

Unmounts the rendered component.

###### Returns

`void`

***

### SetupServer {#setupserver}

> **SetupServer** = `object`

An [MSW](https://mswjs.io/) server running in Node.js.

This is a simplified version of MSW's `SetupServer` type; see
[MSW's docs](https://mswjs.io/docs/api/setup-server) for all its members.

#### Methods

##### resetHandlers() {#resethandlers}

> **resetHandlers**(...`nextHandlers`): `void`

Resets the request handlers to the initial ones, removing those added with
`use`, or to `nextHandlers` if you pass any.

###### Parameters

###### nextHandlers

...`unknown`[]

###### Returns

`void`

##### use() {#use}

> **use**(...`handlers`): `void`

Adds request handlers, which take precedence over the existing ones.

###### Parameters

###### handlers

...`unknown`[]

###### Returns

`void`
