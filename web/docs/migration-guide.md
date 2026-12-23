---
sidebar_label: From 0.27 to 0.28
---

# Migration from 0.27 to 0.28

import InstallInstructions from './_install-instructions.md'

<InstallInstructions version="0.28" />

## What's new in 0.28?

<!-- Nothing here yet -->

## How to migrate?

### 1. Bump the Wasp version

Update the version field in your Wasp config to `^0.28.0`.

<Tabs sideBySide>
  <TabItem value="before" label="Before">
    ```ts title="main.wasp.ts"
    export default app({
      // highlight-next-line
      wasp: { version: "^0.27.0" },
      // ...
    });
    ```
  </TabItem>
  <TabItem value="after" label="After">
    ```ts title="main.wasp.ts"
    export default app({
      // highlight-next-line
      wasp: { version: "^0.28.0" },
      // ...
    });
    ```
  </TabItem>
</Tabs>

And run the following command to update the Wasp libraries in your project:

```shell auto-cli
wasp install
```

### 2. Enjoy your updated Wasp app

That's it!
