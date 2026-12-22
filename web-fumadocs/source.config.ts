import { remarkDirectiveAdmonition } from "fumadocs-core/mdx-plugins";
import { remarkTypeScriptToJavaScript } from "fumadocs-core/mdx-plugins/remark-ts2js";
import { defineConfig } from "fumadocs-mdx/config";
import remarkDirective from "remark-directive";
import { remarkKeepTypeScriptSource } from "./lib/remark-keep-typescript-source";
import { remarkLiteralColons } from "./lib/remark-literal-colons";
import { JS_TS_TAB_GROUP } from "./lib/tab-groups";

export default defineConfig({
  mdxOptions: {
    remarkPlugins: (defaultPlugins) => [
      remarkDirective,
      [
        remarkDirectiveAdmonition,
        {
          types: {
            note: "info",
            info: "info",
            tip: "idea",
            important: "warning",
            caution: "warning",
            warning: "warning",
            danger: "error",
          },
        },
      ],
      remarkLiteralColons,
      remarkKeepTypeScriptSource,
      [remarkTypeScriptToJavaScript, { persist: { id: JS_TS_TAB_GROUP } }],
      ...defaultPlugins,
    ],
    remarkImageOptions: { external: false },
    // For example `gitignore`, `caddyfile` and the old `wasp` DSL.
    rehypeCodeOptions: { fallbackLanguage: "text" },
  },
});
