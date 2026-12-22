import authorsById from "@/content/authors.json";
import { loader } from "fumadocs-core/source";
import { defineCollections } from "fumadocs-mdx/macro";
import { z } from "zod";
import { llmMarkdownOptions } from "./llm-markdown";

const postSchema = z.object({
  title: z.string(),
  title_meta: z.string().optional(),
  description: z.string().optional(),
  authors: z.array(z.string()),
  tags: z.array(z.string()).default([]),
  image: z.string().default("/img/blog/default-cover.png"),
  date: z.coerce.date(),
  readingTime: z.number(),
  can_be_featured: z.boolean().default(true),
  editPath: z.string(),
});

const blog = defineCollections({
  type: "doc",
  dir: "content/blog",
  schema: postSchema,
  postprocess: llmMarkdownOptions,
});

const resources = defineCollections({
  type: "doc",
  dir: "content/resources",
  schema: postSchema,
  postprocess: llmMarkdownOptions,
});

export const blogSource = loader(blog.toFumadocsSource(), {
  baseUrl: "/blog",
  slugs: ({ path }) => getPostSlugs(path),
});

export const resourcesSource = loader(resources.toFumadocsSource(), {
  baseUrl: "/resources",
  slugs: ({ path }) => getPostSlugs(path),
});

export type PostSource = typeof blogSource | typeof resourcesSource;
export type Post = PostSource["$inferPage"];

export interface Author {
  name: string;
  title?: string;
  url?: string;
  image_url?: string;
}

export function getAuthors(post: Post): Author[] {
  const authors: Record<string, Author> = authorsById;
  return post.data.authors.map((id) => authors[id]);
}

export function getPostsByDate(postSource: PostSource): Post[] {
  return [...postSource.getPages()].sort(
    (a, b) =>
      b.data.date.getTime() - a.data.date.getTime() ||
      b.url.localeCompare(a.url),
  );
}

export function getTagSlug(tag: string): string {
  return tag.toLowerCase().replace(/[^a-z0-9]+/g, "-");
}

// `2026-12-08-my-post.mdx` is served at `/2026/12/08/my-post`.
function getPostSlugs(path: string): string[] {
  const [, year, month, day, slug] = path.match(
    /^(\d{4})-(\d{2})-(\d{2})-(.+)\.mdx$/,
  )!;
  return [year, month, day, slug];
}
