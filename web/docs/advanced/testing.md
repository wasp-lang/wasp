---
title: Testing Wasp client code with Vitest
sidebar_label: Testing
description: Write unit tests and React component tests for the client code of a Wasp app with Vitest, and mock queries and APIs.
---

import { CardLink } from '@site/src/components/CardLink'

# Testing

Wasp provides helpers for testing your client code with [Vitest](https://vitest.dev/).

This page covers unit and component tests for your client code. To test your whole app the way a user would, including the server, see [End to end tests](../deployment/ci-cd.md#end-to-end-tests), which shows how to run [Playwright](https://playwright.dev/) tests in CI and links to a working [example app](https://github.com/wasp-lang/e2e-test-example).

## Testing server code

Wasp doesn't provide helpers for testing server code yet. You can follow the progress in [this GitHub issue](https://github.com/wasp-lang/wasp/issues/2049). Until then, [end to end tests](../deployment/ci-cd.md#end-to-end-tests) are a way to cover your server code, since they exercise it through the running app.

## Setting up client tests

### Installing the packages

Install Vitest and the libraries for testing React components:

```bash
npm install -D vitest@5 msw@3 jsdom @testing-library/react @testing-library/jest-dom
```

- [`vitest`](https://vitest.dev/): the test runner.
- [`jsdom`](https://github.com/jsdom/jsdom): a browser environment for your component tests.
- [`@testing-library/react`](https://testing-library.com/docs/react-testing-library/intro/): renders React components and finds elements in them.
- [`@testing-library/jest-dom`](https://github.com/testing-library/jest-dom): adds matchers for checking the page, like `toBeInTheDocument()`.
- [`msw`](https://mswjs.io/): mocks HTTP requests. The [Wasp helpers](#api-reference) use it to mock your queries and APIs.

### Configuring Vitest

Vitest reads its configuration from your `vite.config.ts`, so your tests use the same Vite setup as your app. Add a `test` section to it, built with Wasp's `waspTestConfig` helper:

```ts title="vite.config.ts" auto-js
// highlight-next-line
import { defineConfig } from "vitest/config";
import { wasp } from "wasp/client/vite";
// highlight-next-line
import { waspTestConfig } from "wasp/test";

export default defineConfig({
  plugins: [wasp()],
  // highlight-start
  test: waspTestConfig({
    setupFiles: ["./src/test/setup.ts"],
  }),
  // highlight-end
});
```

`waspTestConfig` sets the Vitest options a Wasp app needs, so Vitest:

- runs the test files in your `src` folder (e.g., `TaskList.test.tsx` or `helpers.spec.js`),
- runs them in `jsdom`, a simulated browser, so your components can render,
- gives your client code a placeholder server URL, since your tests mock the server instead of running it.

The options you pass to `waspTestConfig` are regular [Vitest options](https://vitest.dev/config/), and they override Wasp's. Here, `setupFiles` runs `src/test/setup.ts` before each test file. Create it:

```ts title="src/test/setup.ts" auto-js
import "@testing-library/jest-dom/vitest";
import { cleanup } from "@testing-library/react";
import { afterEach } from "vitest";

afterEach(() => {
  cleanup();
});
```

It prepares every test file in two ways:

- It adds matchers for checking the page, like `expect(button).toBeInTheDocument()`.
- It removes what a test rendered when the test ends, so the next test starts with an empty page.

:::caution Keep Vitest out of `.wasp`
When Wasp compiles your app, it puts a compiled copy of your `src` folder in `.wasp/out/user`, test files included.
`waspTestConfig` only looks for tests in `src`, so Vitest ignores the copies.
If you set your own `include`, or configure Vitest without `waspTestConfig`, make sure Vitest doesn't find them. Otherwise, it runs each test twice, and keeps running the copy of a test you deleted.
Either limit `include` to your `src` folder, or exclude the copies:

```ts title="vite.config.ts" auto-js
import { configDefaults, defineConfig } from "vitest/config";

export default defineConfig({
  // ...
  test: {
    // ...
    exclude: [...configDefaults.exclude, ".wasp/out/user/**"],
  },
});
```
:::

### Running your tests

Add a script for running your tests to your `package.json`:

```json title="package.json"
{
  "scripts": {
    "test": "vitest"
  }
}
```

Your tests import code from the Wasp SDK, which Wasp generates when it compiles your app.
Keep `wasp dev` running in one terminal, and run your tests in another:

```sh
npm test
```

Vitest watches your files and reruns the affected tests when you change them. In CI, it runs the tests once instead. There, generate the SDK with `wasp compile` before running the tests:

```sh
wasp compile
npm test
```

### Running tests visually

Vitest has a [UI](https://vitest.dev/guide/ui) that shows your test results in the browser. Install it and start Vitest with it:

```sh
npm install -D @vitest/ui
npm test -- --ui
```

## Writing client tests

### Testing plain functions

Functions that don't render components or call your server (through queries, actions, or APIs) need no extra setup. Import them and test them like in any other project:

```ts title="src/tasks/helpers.ts" auto-js
import type { Task } from "wasp/entities";

export function areThereAnyTasks(tasks: Task[]): boolean {
  return tasks.length !== 0;
}
```

```ts title="src/tasks/helpers.test.ts" auto-js
import { expect, test } from "vitest";
import { areThereAnyTasks } from "./helpers";

test("areThereAnyTasks", () => {
  expect(areThereAnyTasks([])).toBe(false);
});
```

### Testing components

Wasp wraps every page of your app in providers: React Query for queries and actions, and React Router for links.
A component that uses queries, actions, or links fails to render without them.

`renderInContext` from `wasp/client/test` renders a component inside the same providers:

```tsx title="src/tasks/TasksHeader.tsx" auto-js
import { Link } from "wasp/client/router";

export function TasksHeader() {
  return (
    <div>
      <h1>Your tasks</h1>
      <Link to="/">Back home</Link>
    </div>
  );
}
```

```tsx title="src/tasks/TasksHeader.test.tsx" auto-js
import { screen } from "@testing-library/react";
import { expect, test } from "vitest";
import { renderInContext } from "wasp/client/test";
import { TasksHeader } from "./TasksHeader";

test("links back home", () => {
  renderInContext(<TasksHeader />);

  expect(screen.getByRole("link", { name: "Back home" })).toBeInTheDocument();
});
```

### Mocking your queries

A component that calls `useQuery` sends a request to your server. To test the component without running the server, mock the query's response.

Call `mockServer` once at the top of your test file. It starts a mock server for the file and returns `mockQuery`, which takes a query and the data it should return:

```tsx title="src/tasks/TaskList.tsx" auto-js
import { getTasks, useQuery } from "wasp/client/operations";

export function TaskList() {
  const { data: tasks } = useQuery(getTasks);

  return (
    <ul>
      {tasks?.map((task) => (
        <li key={task.id}>
          <input type="checkbox" checked={task.isDone} readOnly />
          {task.description}
        </li>
      ))}
    </ul>
  );
}
```

```tsx title="src/tasks/TaskList.test.tsx" auto-js
import { screen } from "@testing-library/react";
import { expect, test } from "vitest";
import { getTasks } from "wasp/client/operations";
import { mockServer, renderInContext } from "wasp/client/test";
import { TaskList } from "./TaskList";

const { mockQuery } = mockServer();

test("shows the tasks", async () => {
  mockQuery(getTasks, [
    { id: 1, description: "Buy milk", isDone: true, userId: 1 },
  ]);

  renderInContext(<TaskList />);

  await screen.findByText("Buy milk");
  expect(screen.getByRole("checkbox")).toBeChecked();
});
```

`mockServer` resets the mocks after each test, so every test mocks the data it needs.

### Mocking your APIs

If your component calls one of your [APIs](../features/apis.md), mock the API with `mockApi`. It takes the API's HTTP method and path, and the JSON it should respond with:

```tsx title="src/tasks/TaskStats.tsx" auto-js
import { useEffect, useState } from "react";
import { api } from "wasp/client/api";

export function TaskStats() {
  const [doneTasks, setDoneTasks] = useState<number>();

  useEffect(() => {
    api
      .get("/stats")
      .json<{ doneTasks: number }>()
      .then((stats) => setDoneTasks(stats.doneTasks));
  }, []);

  return <p>{doneTasks} tasks done</p>;
}
```

```tsx title="src/tasks/TaskStats.test.tsx" auto-js
import { screen } from "@testing-library/react";
import { test } from "vitest";
import { HttpMethod } from "wasp/client";
import { mockServer, renderInContext } from "wasp/client/test";
import { TaskStats } from "./TaskStats";

const { mockApi } = mockServer();

test("shows the stats", async () => {
  mockApi({ method: HttpMethod.Get, path: "/stats" }, { doneTasks: 3 });

  renderInContext(<TaskStats />);

  await screen.findByText("3 tasks done");
});
```

## API reference

<CardLink
  to="../api/wasp/test#wasptestconfig"
  kind="api"
  title="waspTestConfig"
  description="Configure Vitest with the defaults a Wasp app needs."
/>

<CardLink
  to="../api/wasp/client/test#renderincontext"
  kind="api"
  title="renderInContext"
  description="Render a component with the providers Wasp needs."
/>

<CardLink
  to="../api/wasp/client/test#mockserver-1"
  kind="api"
  title="mockServer"
  description="Set up a mock server and mock your Queries and APIs."
/>

<CardLink
  to="../api/wasp/client/test#wasptestwrapper"
  kind="api"
  title="WaspTestWrapper"
  description="Wrap your own Testing Library renders in the providers Wasp needs."
/>
