import { ApiKindIcon } from "@/components/api/api-kind";
import { loader } from "fumadocs-core/source";
import { pageSchema } from "fumadocs-core/source/schema";
import { defineDocs } from "fumadocs-mdx/macro";
import { z } from "zod";
import { llmMarkdownOptions } from "./llm-markdown";

const apiSchema = z.object({
  kind: z.enum([
    "class",
    "component",
    "enum",
    "function",
    "interface",
    "type",
    "variable",
  ]),
  module: z.string(),
  experimental: z.boolean(),
});

export type ApiInfo = z.infer<typeof apiSchema>;

const docs = defineDocs({
  dir: "content/docs",
  docs: {
    postprocess: llmMarkdownOptions,
    schema: pageSchema.extend({
      title: z.string(),
      heading: z.string().optional(),
      sidebar_label: z.string().optional(),
      comments: z.boolean().default(false),
      editPath: z.string().optional(),
      api: apiSchema.optional(),
    }),
  },
});

export const source = loader(docs.toFumadocsSource(), {
  baseUrl: "/docs",
  pageTree: {
    transformers: [
      {
        file(node, filePath) {
          const file = filePath ? this.storage.read(filePath) : undefined;
          if (file?.format !== "page") return node;
          const { sidebar_label: sidebarLabel, api } = file.data;
          return {
            ...node,
            name: sidebarLabel ?? node.name,
            icon: api ? <ApiKindIcon kind={api.kind} /> : node.icon,
          };
        },
      },
    ],
  },
});

export type DocsPageEntry = (typeof source)["$inferPage"];
