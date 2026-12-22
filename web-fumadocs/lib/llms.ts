import { llms } from "fumadocs-core/source";
import {
  type Post,
  type PostSource,
  blogSource,
  getPostsByDate,
  resourcesSource,
} from "./posts";
import { SITE_URL } from "./site";
import { type DocsPageEntry, source } from "./source";

const INTRO = `# Wasp

> Wasp is a full-stack web framework with batteries included for React, Node.js, and Prisma.
> It handles auth, database, routing, deployment, and more out of the box,
> letting you build production-ready apps faster with less boilerplate.`;

const OTHER_RESOURCES = `## Other Resources

- [Wasp Developer Discord](https://discord.com/invite/rzdnErX)
- [Open SaaS - Free, Open-Source SaaS Boilerplate built on Wasp](https://opensaas.sh)
- [Wasp GitHub](https://github.com/wasp-lang/wasp)`;

// Docs about the project, not about building with Wasp.
const IGNORED_DOC_URLS = new Set(
  ["telemetry", "contributing", "vision", "contact"].map((p) => `/docs/${p}`),
);

const docsLlms = llms(source, {
  renderPage: renderMarkdown,
  filter: (page) => !IGNORED_DOC_URLS.has(page.url),
});

export async function getLlmFilePaths(): Promise<string[]> {
  const docsPaths = await docsLlms.files();
  const ignoredDocsPaths = Array.from(IGNORED_DOC_URLS, (url) => `${url}.md`);
  const postPaths = getAllPosts().map((post) => `${post.url}.md`);
  return [...new Set([...docsPaths, ...ignoredDocsPaths, ...postPaths])];
}

export async function serveLlmFile(path: string): Promise<Response> {
  if (path === "/llms.txt") {
    return createTextResponse(await getLlmsTxt());
  }

  const url = path.replace(/\.md$/, "");
  const page =
    getAllPosts().find((post) => post.url === url) ?? source.getPageByUrl(url);
  if (path.endsWith(".md") && page) {
    return createTextResponse(await renderMarkdown(page));
  }

  const response = await docsLlms.serve(path);
  return response ?? new Response("Not found", { status: 404 });
}

async function getLlmsTxt(): Promise<string> {
  const docsIndex = await (await docsLlms.serve("/llms.txt"))!.text();
  const sections = [
    INTRO,
    docsIndex.replace(/^# .*\n/, "").trim(),
    renderPostsIndex("Blogposts", blogSource),
    renderPostsIndex("Resources", resourcesSource),
    OTHER_RESOURCES,
  ];
  return absolutizeLinks(sections.join("\n\n")) + "\n";
}

function renderPostsIndex(title: string, postSource: PostSource): string {
  const links = getPostsByDate(postSource).map(
    (post) => `- [${post.data.title}](${post.url}.md)`,
  );
  return `## ${title}\n\n${links.join("\n")}`;
}

async function renderMarkdown(page: DocsPageEntry | Post): Promise<string> {
  const markdown = await page.data.getText("processed");
  const description = page.data.description
    ? `> ${page.data.description}\n\n`
    : "";
  const content = removeRenderingSyntax(markdown);
  return `# ${page.data.title}\n\n${description}${absolutizeLinks(content)}`;
}

function removeRenderingSyntax(markdown: string): string {
  return markdown
    .replace(/^.*\[!code [^\]]+\].*\n/gm, "")
    .replace(/^import .* from ["']@(site|docusaurus|theme|\/).*\n/gm, "")
    .replace(/\{\/\* truncate \*\/\}\n*/g, "")
    .trim();
}

function absolutizeLinks(markdown: string): string {
  return markdown.replace(/\]\(\//g, `](${SITE_URL}/`);
}

function getAllPosts(): Post[] {
  return [...blogSource.getPages(), ...resourcesSource.getPages()];
}

function createTextResponse(text: string): Response {
  return new Response(text, {
    headers: { "Content-Type": "text/markdown; charset=utf-8" },
  });
}
