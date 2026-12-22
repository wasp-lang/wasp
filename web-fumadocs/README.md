# Wasp website on Fumadocs (prototype)

The content comes from [`web/`](../web). `scripts/import-content.mts` converts it into `content/`, which is not checked in.

```sh
pnpm install
pnpm run dev   # http://localhost:3003
pnpm run build # static site in `out/`
pnpm run start # serves `out/`
```

The sidebar is defined in the `sidebar/**/meta.json` files.
