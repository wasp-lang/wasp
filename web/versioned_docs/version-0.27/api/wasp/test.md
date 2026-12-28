# wasp/test

The helper for configuring [Vitest](https://vitest.dev/) to test your
client code. The helpers you use inside your tests are in
[`wasp/client/test`](client/test.md).

## Type Aliases

### TestConfig {#testconfig}

> **TestConfig** = `NonNullable`\<`ViteUserConfig`\[`"test"`\]\>

The `test` options of your Vitest config, which [waspTestConfig](#wasptestconfig) takes
and returns.

## Functions

### waspTestConfig() {#wasptestconfig}

> **waspTestConfig**(`options?`): `InlineConfig`

Returns the Vitest options for the `test` section of your `vite.config.ts`,
with the defaults a Wasp app needs:

- `environment`: `"jsdom"`, a simulated browser, so your components can
  render.
- `include`: the test files in your `src` folder (e.g. `TaskList.test.tsx`
  or `helpers.spec.js`).
- `env`: a placeholder `REACT_APP_API_URL`, since your tests mock the
  server instead of running it.

#### Parameters

##### options?

`InlineConfig`

[Vitest options](https://vitest.dev/config/). They override
the defaults, except `env`: Wasp merges it with the default `env`, and your
variables take precedence.

#### Returns

`InlineConfig`

#### Example

```ts
import { defineConfig } from "vitest/config";
import { wasp } from "wasp/client/vite";
import { waspTestConfig } from "wasp/test";

export default defineConfig({
  plugins: [wasp()],
  test: waspTestConfig({
    setupFiles: ["./src/test/setup.ts"],
  }),
});
```

#### See

[Testing](https://wasp.sh/docs/advanced/testing)
