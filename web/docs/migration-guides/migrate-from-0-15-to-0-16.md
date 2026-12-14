---
title: Migration from 0.15.X to 0.16.X
---

## What's new in 0.16.0?

### Env variables validation with Zod

Wasp now uses Zod to validate environment variables, allowing it to fail faster if something is misconfigured. This means you’ll get more relevant error messages when running your app with incorrect env variables.

You can also use Zod to validate your own environment variables. Here’s an example:

```ts
// src/env.ts
import * as z from 'zod'

import { defineEnvValidationSchema } from 'wasp/env'

export const serverEnvValidationSchema = defineEnvValidationSchema(
  z.object({
    STRIPE_API_KEY: z.string({
      required_error: 'STRIPE_API_KEY is required.',
    }),
  })
)

// main.wasp
app myApp {
  ...
  server: {
    envValidationSchema: import { serverEnvValidationSchema } from "@src/env",
  },
}
```

Read more about it in the [env variables](../project/env-vars.md#custom-env-var-validations) section of the docs.

## How to migrate?

To migrate your Wasp app from 0.15.X to 0.16.X, follow these steps:

### 1. Bump the Wasp version

Update the version field in your Wasp file to `^0.16.0`:

```wasp title="main.wasp"
app MyApp {
  wasp: {
    // highlight-next-line
    version: "^0.16.0"
  },
}
```

#### 1.1 Additional step for Wasp TS Config users
If you're using [Wasp's new TS config](../general/wasp-ts-config.md), you must
also rerun the `wasp ts-setup` command in your project. This command updates
the path for the `wasp-config` package in your `package.json`.

### 2. Update the `package.json` file

Make sure to explicitly add `react-dom` and `react-router-dom` to your `package.json` file:

```json
{
  "dependencies": {
    // highlight-start
    "react-dom": "^18.2.0",
    "react-router-dom": "^6.26.2"
    // highlight-end
  }
}
```
### 3. Update the `tsconfig.json` file
Wasp now internally works with TypeScript project references, so you'll have to
update your `tsconfig.json` (Wasp will validate your `tsconfig.json` and warn
you if you forget something). Here are all the properties you must change:

  ```json
  {
    "compilerOptions": {
      // ...
      "composite": true,
      "skipLibCheck": true,
      "outDir": ".wasp/out/user"
    },
    "include": [
      "src"
    ]
  }
  ```


### 4. Enjoy your updated Wasp app


That's it!

You should now be able to run your app with the new Wasp 0.16.0.

## Updating to 0.16.9 {#updating-to-0-16-9}

Wasp 0.16.9 fixes two security vulnerabilities ([GHSA-xpfx-m9jf-3jp6](https://github.com/wasp-lang/wasp/security/advisories/GHSA-xpfx-m9jf-3jp6) and [GHSA-jrgr-h4w3-5jx5](https://github.com/wasp-lang/wasp/security/advisories/GHSA-jrgr-h4w3-5jx5)). To update your app from an earlier 0.16 version, follow these steps:

### 1. Install Wasp 0.16.9

Run the installer with the exact version:

```shell
curl -sSL https://get.wasp.sh/installer.sh | sh -s -- -v 0.16.9
```

Then run `wasp version` to check that you are using 0.16.9. If you install Wasp in other places, such as your CI, update the version there too.

If the Wasp file in your project has an exact version in its `version` field, change it to `^0.16.9`.

### 2. Update how you connect related data in Automatic CRUD

**If you don't use [Automatic CRUD](../data-model/crud.md), or all your `create` and `update` operations have an `overrideFn`, you can skip this step.**

The default `create` and `update` operations now accept only the entity's own fields, including foreign keys.

They no longer accept related entities as nested objects, so to set a relation, provide its foreign key instead:

<Tabs>
<TabItem value="before" label="Before">

```tsx title="src/TaskList.tsx"
await createTask({
  description,
  user: { connect: { id: user.id } },
})
```

</TabItem>
<TabItem value="after" label="After">

```tsx title="src/TaskList.tsx"
await createTask({
  description,
  // highlight-next-line
  userId: user.id,
})
```

</TabItem>
</Tabs>

If you need to create or update related entities in the same call, write your own implementation with an [`overrideFn`](../data-model/crud.md).

### 3. Deploy, then log everyone out

Deploy your app with the new version.

Updating doesn't remove sessions or login identities that an attacker already created. Check the advisories ([GHSA-xpfx-m9jf-3jp6](https://github.com/wasp-lang/wasp/security/advisories/GHSA-xpfx-m9jf-3jp6) and [GHSA-jrgr-h4w3-5jx5](https://github.com/wasp-lang/wasp/security/advisories/GHSA-jrgr-h4w3-5jx5)) to see if your app was affected. If it was, do this after you deploy:

1. Delete all rows from the `Session` table in your production database:

   ```sql
   DELETE FROM "Session";
   ```

   All your users will need to log in again. If you plan to investigate a possible compromise, save a copy of the table first.

2. Review the `AuthIdentity` table for identities that don't belong.
