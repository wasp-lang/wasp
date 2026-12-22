/*
Imports the Docusaurus content from `web/` into `content/`, converted to
Fumadocs syntax. `web/` stays the source of truth while this is a prototype.
If we migrate, we run this once, commit `content/` and delete the script.
*/
import * as fs from "node:fs";
import * as path from "node:path";
import { Application } from "typedoc";
import { parse as parseYaml, stringify as stringifyYaml } from "yaml";
import { generateApiReference } from "./api-reference/generate.ts";
import { readLegacyAnchors } from "./api-reference/legacy-anchors.ts";

const projectDir = path.resolve(import.meta.dirname, "..");
const webDir = path.resolve(projectDir, "../web");
const contentDir = path.join(projectDir, "content");
const partialsDir = path.join(contentDir, "partials");
const sidebarDir = path.join(projectDir, "sidebar");
const legacyApiDir = path.join(webDir, "docs/api");

const latestWaspVersion: string = JSON.parse(
  fs.readFileSync(path.join(webDir, "versions.json"), "utf8"),
)[0];
const PLACEHOLDERS: Record<string, string> = {
  "{latestWaspVersion}": `^${latestWaspVersion}`,
  "{pinnedLatestWaspVersion}": latestWaspVersion,
  "{minimumNodeJsVersion}": "26.15.1",
};

const IGNORED_FILES = new Set(["CLAUDE.md", "writingguide.md"]);

interface Doc {
  sourcePath: string;
  outputPath: string;
  url: string;
}

interface Partial {
  name: string;
  sourcePath: string;
}

type Frontmatter = Record<string, unknown>;

const docs = collectDocs();
const docUrlBySourcePath = new Map(docs.map((d) => [d.sourcePath, d.url]));
const docUrls = new Set(docs.map((d) => d.url));
const unresolvedLinks: string[] = [];
let apiUrlsByName = new Map<string, string>();

async function main(): Promise<void> {
  fs.rmSync(contentDir, { recursive: true, force: true });
  await importApiReference();
  importDocs();
  importPosts("blog");
  importPosts("resources");
  importPartials();
  importPage("src/pages/privacy-policy.md");
  importAuthors();
  fs.cpSync(sidebarDir, path.join(contentDir, "docs"), { recursive: true });
  reportUnresolvedLinks();
}

async function importApiReference(): Promise<void> {
  const app = await Application.bootstrapWithPlugins({
    options: path.join(import.meta.dirname, "api-reference/typedoc.json"),
    logLevel: "Error",
  });
  const project = await app.convert();
  if (!project) {
    throw new Error("TypeDoc couldn't read the API.");
  }
  apiUrlsByName = await generateApiReference(
    app.serializer.projectToObject(project, projectDir),
    path.join(contentDir, "docs/api"),
    replacePlaceholders,
  );
}

function importDocs(): void {
  for (const doc of docs) {
    const { frontmatter, body } = readMarkdown(doc.sourcePath);
    const { title, heading, bodyWithoutTitle } = extractTitle(
      frontmatter,
      body,
    );
    // The URL comes from the output path.
    const { slug: _slug, ...rest } = frontmatter;
    writeMarkdown(
      doc.outputPath,
      {
        ...rest,
        title,
        heading,
        editPath: path.relative(webDir, doc.sourcePath),
      },
      convertMarkdown(bodyWithoutTitle, doc.sourcePath),
    );
  }
}

function importPosts(collection: "blog" | "resources"): void {
  const sourceDir = path.join(webDir, collection);
  for (const sourcePath of listMarkdownFiles(sourceDir)) {
    const { frontmatter, body } = readMarkdown(sourcePath);
    const relativePath = path.relative(sourceDir, sourcePath);
    const [, date, slug] = relativePath.match(
      /^(\d{4}-\d{2}-\d{2})-(.+?)(?:\/index)?\.mdx?$/,
    )!;
    writeMarkdown(
      path.join(contentDir, collection, `${date}-${slug}.mdx`),
      {
        ...frontmatter,
        date: frontmatter.date ?? date,
        readingTime: estimateReadingTime(body),
        editPath: path.relative(webDir, sourcePath),
      },
      convertMarkdown(body, sourcePath),
    );
  }
}

function importPartials(): void {
  for (const collection of ["docs", "blog"]) {
    const sourceDir = path.join(webDir, collection);
    const partialPaths = listFiles(sourceDir).filter(isPartial);
    for (const sourcePath of partialPaths) {
      const body = fs.readFileSync(sourcePath, "utf8");
      writeFile(getPartialPath(sourcePath), convertMarkdown(body, sourcePath));
    }
  }
}

function importPage(relativePath: string): void {
  const sourcePath = path.join(webDir, relativePath);
  const { frontmatter, body } = readMarkdown(sourcePath);
  const { title, bodyWithoutTitle } = extractTitle(frontmatter, body);
  writeMarkdown(
    path.join(contentDir, "pages", `${path.parse(relativePath).name}.mdx`),
    { ...frontmatter, title },
    convertMarkdown(bodyWithoutTitle, sourcePath),
  );
}

function importAuthors(): void {
  const authors = parseYaml(
    fs.readFileSync(path.join(webDir, "blog/authors.yml"), "utf8"),
  );
  writeFile(
    path.join(contentDir, "authors.json"),
    JSON.stringify(authors, null, 2),
  );
}

function collectDocs(): Doc[] {
  const docsDir = path.join(webDir, "docs");
  const sourcePaths = listMarkdownFiles(docsDir).filter(
    (p) => !p.startsWith(legacyApiDir),
  );
  const routes = new Set(sourcePaths.map((p) => getDocRoute(docsDir, p)));
  return sourcePaths.map((sourcePath) => {
    const route = getDocRoute(docsDir, sourcePath);
    const slug = readMarkdown(sourcePath).frontmatter.slug as
      | string
      | undefined;
    const urlPath = (slug ?? route).replace(/^\//, "");
    // Fumadocs shows a page as the link of its folder when it is the index.
    const isFolderPage = [...routes].some((r) => r.startsWith(`${route}/`));
    const outputRoute =
      urlPath === "" || isFolderPage ? `${urlPath}/index` : urlPath;
    return {
      sourcePath,
      outputPath: path.join(
        contentDir,
        "docs",
        getSidebarFolder(urlPath),
        `${outputRoute}.mdx`,
      ),
      url: `/docs/${urlPath}`.replace(/\/$/, ""),
    };
  });
}

function getDocRoute(docsDir: string, sourcePath: string): string {
  return path
    .relative(docsDir, sourcePath)
    .replace(/\.mdx?$/, "")
    .replace(/(^|\/)\d+-/g, "$1")
    .replace(/(^|\/)index$/, "");
}

// Guides are their own tab. The rest goes to the "Docs" tab, whose
// folder is in parentheses so it doesn't affect the URLs.
function getSidebarFolder(urlPath: string): string {
  return /^guides(\/|$)/.test(urlPath) ? "" : "(docs)";
}

function convertMarkdown(markdown: string, sourcePath: string): string {
  const partials = findPartials(markdown, sourcePath);
  const withPartials = replacePartials(markdown, partials);
  const converted = mapSegments(withPartials, {
    code: convertCodeBlock,
    prose: (prose) => convertProse(prose, sourcePath),
  });
  return replacePlaceholders(converted);
}

function convertProse(prose: string, sourcePath: string): string {
  return [
    convertHtmlComments,
    convertHeadingIds,
    convertAdmonitionTitles,
    convertLanguageSwitches,
    convertImports,
    convertImportedImages,
    removeSpacerLineBreaks,
    convertCodeSnippets,
    removeInlineToc,
    groupCardLinks,
    (text: string) => convertLinks(text, sourcePath),
  ].reduce((text, convert) => convert(text), prose);
}

function convertHtmlComments(prose: string): string {
  return prose.replace(/<!--([\s\S]*?)-->/g, "{/*$1*/}");
}

function convertHeadingIds(prose: string): string {
  return prose.replace(
    /^(\s*#{1,6} .*?)\s*\\?\{#([^}\s]+)\}\s*$/gm,
    "$1 [#$2]",
  );
}

function convertAdmonitionTitles(prose: string): string {
  return prose.replace(/^(\s*:{3,}[a-z]+) +([^[\s].*)$/gm, "$1[$2]");
}

// The prose always describes the TypeScript version of the code.
function convertLanguageSwitches(prose: string): string {
  return prose
    .replace(/<ShowForJs>[\s\S]*?<\/ShowForJs>/g, "")
    .replace(/<\/?ShowForTs>/g, "")
    .replace(/(\w\.)\{jsx?,(tsx?)\}/g, "$1$2");
}

// Components that need client-side JavaScript have to come from a client module.
const CLIENT_COMPONENTS =
  /^import .*["'](?:.*\/(?:SecretGeneratorBlock|CollapsibleCode|HtmlEmbed|OAuthFlowEmbed|CopySectionButton|WaspV1Signup|LandingPagesCarousel|LandingPagesGrid)|react-player)["'];?$/;
const GLOBAL_COMPONENTS =
  /^import .*["'](@theme\/(Tabs|TabItem|CodeBlock)|.*\/(TsJsHelpers|TutorialAction|CardLink))["'];?$/;

function convertImports(prose: string): string {
  return prose
    .split("\n")
    .filter((line) => !GLOBAL_COMPONENTS.test(line))
    .map((line) =>
      CLIENT_COMPONENTS.test(line)
        ? line
            .replace(/^import (\w+) from/, "import { $1 } from")
            .replace(/["'].*["']/, '"@/components/web-client"')
        : line,
    )
    .join("\n");
}

// An imported image is an object in Next.js, and a URL in Docusaurus.
function convertImportedImages(prose: string): string {
  return prose.replace(/src=\{(\w+(?:Screenshot|Gif))\}/g, "src={$1.src}");
}

// Images already have margins.
function removeSpacerLineBreaks(prose: string): string {
  return prose.replace(/^<br \/>$/gm, "");
}

function convertCodeSnippets(prose: string): string {
  return prose
    .replace(/^import \{ CodeSnippetSideBySide \}.*$/gm, "")
    .replace(/<CodeSnippetSideBySide>/g, "<Tabs sideBySide>")
    .replace(/<\/CodeSnippetSideBySide>/g, "</Tabs>")
    .replace(
      /<CodeSnippetSideBySide\.Panel title="([^"]*)"[^>]*>/g,
      '<TabItem value="$1">',
    )
    .replace(/<\/CodeSnippetSideBySide\.Panel>/g, "</TabItem>");
}

// The post layout already shows a table of contents.
function removeInlineToc(prose: string): string {
  return prose
    .replace(/^import TOCInline .*$/gm, "")
    .replace(/<TOCInline[\s\S]*?\/>/g, "");
}

function groupCardLinks(prose: string): string {
  return prose.replace(
    /^( *)<CardLink\b[^>]*\/>(?:\s*<CardLink\b[^>]*\/>)*/gm,
    (cardLinks, indent: string) =>
      `${indent}<Cards>\n${cardLinks}\n${indent}</Cards>`,
  );
}

function convertLinks(prose: string, sourcePath: string): string {
  const resolve = (href: string) => resolveLink(href, sourcePath);
  return prose
    .replace(
      /(\]\()([^)\s]+)/g,
      (_match, prefix: string, href: string) => prefix + resolve(href),
    )
    .replace(
      /(\b(?:to|href)=["'])([^"']+)/g,
      (_match, prefix: string, href: string) => prefix + resolve(href),
    )
    .replace(
      /(from ["'])(\.[^"']+)/g,
      (_match, prefix: string, specifier: string) =>
        prefix + resolveImport(specifier, sourcePath),
    );
}

function resolveLink(href: string, sourcePath: string): string {
  if (/^([a-z]+:|#|\/\/)/i.test(href) || href === "...") {
    return href;
  }
  if (href.startsWith("../static/")) {
    return href.replace("../static", "");
  }
  const postLink = href.match(/^\.\/(\d{4})-(\d{2})-(\d{2})-(.+)\.mdx?$/);
  if (postLink) {
    return `/blog/${postLink.slice(1).join("/")}`;
  }

  const [pathname, hash] = href.split("#");
  const apiImportPath = getApiImportPath(pathname, sourcePath);
  if (apiImportPath) {
    const apiUrl = resolveApiUrl(apiImportPath, hash);
    if (!apiUrl) {
      unresolvedLinks.push(`${path.relative(webDir, sourcePath)}: ${href}`);
    }
    return apiUrl ?? href;
  }

  const url = resolveDocUrl(pathname, sourcePath);
  if (url === undefined) {
    const isDocsLink =
      !pathname.startsWith("/") || pathname.startsWith("/docs");
    const isOldVersionLink = /^\/docs\/\d/.test(pathname);
    if (isOldVersionLink) {
      return `https://wasp.sh${href}`;
    }
    if (isDocsLink) {
      unresolvedLinks.push(`${path.relative(webDir, sourcePath)}: ${href}`);
    }
    return href;
  }
  return hash ? `${url}#${hash}` : url;
}

/** For example, `../api/wasp/client.md` links to the page of `wasp/client`. */
function getApiImportPath(
  pathname: string,
  sourcePath: string,
): string | undefined {
  const linkedPath = pathname.startsWith("/")
    ? path.join(webDir, pathname)
    : path.resolve(path.dirname(sourcePath), pathname);
  const importPath = path.relative(legacyApiDir, linkedPath);
  return importPath === "" || importPath.startsWith("..")
    ? undefined
    : importPath.replace(/\.md$/, "");
}

/** Each name has its own page, instead of an anchor on the module's page. */
function resolveApiUrl(
  importPath: string,
  anchor?: string,
): string | undefined {
  if (!anchor) return apiUrlsByName.get(importPath);

  const anchors = readLegacyAnchors(
    path.join(legacyApiDir, `${importPath}.md`),
  );
  const name = anchors.get(anchor);
  const [symbolName] = name?.split(".") ?? [];
  return (
    apiUrlsByName.get(`${importPath}#${name}`) ??
    apiUrlsByName.get(`${importPath}#${symbolName}`)
  );
}

function resolveDocUrl(
  pathname: string,
  sourcePath: string,
): string | undefined {
  const docsDir = path.join(webDir, "docs");
  const isAbsolute = pathname.startsWith("/");
  const filePath = isAbsolute
    ? path.join(docsDir, pathname)
    : path.resolve(path.dirname(sourcePath), pathname);
  const urlByFile = docUrlBySourcePath.get(filePath);
  if (urlByFile) {
    return urlByFile;
  }

  const url = isAbsolute
    ? pathname.replace(/\/$/, "")
    : `/docs/${getDocRoute(docsDir, filePath)}`;
  return docUrls.has(url) ? url : undefined;
}

function resolveImport(specifier: string, sourcePath: string): string {
  const importedPath = path.resolve(path.dirname(sourcePath), specifier);
  return `@site/${path.relative(webDir, importedPath)}`;
}

function findPartials(markdown: string, sourcePath: string): Partial[] {
  const imports = markdown.matchAll(
    /^import (\w+) from ["'](.*\/\\?_[^"']+\.mdx?)["'];?$/gm,
  );
  return Array.from(imports, ([, name, specifier]) => ({
    name,
    sourcePath: path.resolve(
      path.dirname(sourcePath),
      specifier.replaceAll("\\", ""),
    ),
  }));
}

function replacePartials(markdown: string, partials: Partial[]): string {
  let result = markdown;
  for (const partial of partials) {
    const source = fs.readFileSync(partial.sourcePath, "utf8");
    result = result
      .replace(new RegExp(`^import ${partial.name} from .*\\n`, "m"), "")
      .replace(
        new RegExp(`<${partial.name}\\b([^>]*?)/>`, "g"),
        (_match, attributes: string) =>
          source.includes("props.")
            ? renderPartialWithProps(source, partial, parseProps(attributes))
            : `<include cwd>${path.relative(projectDir, getPartialPath(partial.sourcePath))}</include>`,
      );
  }
  return result;
}

// `<include>` doesn't support props, so we inline the few partials that have them.
function renderPartialWithProps(
  source: string,
  partial: Partial,
  props: Record<string, string>,
): string {
  const evaluate = (expression: string): string =>
    new Function("props", `return ${expression}`)(props);
  return convertPartialLinks(source, partial)
    .replace(/^import .*\n/gm, "")
    .replace(
      /<CodeBlock language="(\w+)">\{([\s\S]*?)\}<\/CodeBlock>/g,
      (_match, language: string, expression: string) =>
        `\`\`\`${language}\n${evaluate(expression.trim()).trim()}\n\`\`\``,
    )
    .replace(/\{(props\.\w+)\}/g, (_match, expression: string) =>
      evaluate(expression),
    )
    .trim();
}

function convertPartialLinks(source: string, partial: Partial): string {
  return source.replace(
    /(\]\()([^)\s]+)/g,
    (_match, prefix: string, href: string) =>
      prefix + resolveLink(href, partial.sourcePath),
  );
}

function parseProps(attributes: string): Record<string, string> {
  return Object.fromEntries(
    Array.from(
      attributes.matchAll(/(\w+)=["{]*([^"}]*)["}]*/g),
      ([, name, value]) => [name, value],
    ),
  );
}

function convertCodeBlock(codeBlock: string): string {
  const [openingFence, ...lines] = codeBlock.split("\n");
  const code = lines.join("\n").replaceAll("$HOLE$", "/* ... */");
  return `${convertCodeMeta(openingFence)}\n${convertHighlights(code)}`;
}

function convertCodeMeta(openingFence: string): string {
  const withoutHole = openingFence.replace(/ with-hole\b/, "");
  if (!/ auto-js\b/.test(withoutHole)) {
    return withoutHole;
  }
  const title = withoutHole.match(/title="([^"]*)"/)?.[1];
  const jsTitle = title?.replace(/\.ts(x?)$/, ".js$1");
  const jsMeta = jsTitle ? `ts2js='title="${jsTitle}"'` : "ts2js";
  return withoutHole.replace(/auto-js\b/, jsMeta);
}

function convertHighlights(code: string): string {
  const lines = code.split("\n");
  return lines
    .flatMap((line, index) => {
      if (line.includes("highlight-next-line")) {
        return line.replace("highlight-next-line", "[!code highlight:1]");
      }
      if (line.includes("highlight-start")) {
        const length = lines
          .slice(index + 1)
          .findIndex((l) => l.includes("highlight-end"));
        return line.replace("highlight-start", `[!code highlight:${length}]`);
      }
      return line.includes("highlight-end") ? [] : line;
    })
    .join("\n");
}

function mapSegments(
  markdown: string,
  convert: Record<"code" | "prose", (segment: string) => string>,
): string {
  const segments: { type: "code" | "prose"; lines: string[] }[] = [
    { type: "prose", lines: [] },
  ];
  let fence: string | undefined;
  for (const line of markdown.split("\n")) {
    const lineFence = line.match(/^\s*(?:[-*] |\d+\. )?\s*(`{3,}|~{3,})/)?.[1];
    if (!fence && lineFence) {
      fence = lineFence;
      segments.push({ type: "code", lines: [line] });
    } else if (fence && line.trim() === fence) {
      segments.at(-1)!.lines.push(line);
      segments.push({ type: "prose", lines: [] });
      fence = undefined;
    } else {
      segments.at(-1)!.lines.push(line);
    }
  }
  return segments
    .map(({ type, lines }) => convert[type](lines.join("\n")))
    .join("\n");
}

function replacePlaceholders(text: string): string {
  return Object.entries(PLACEHOLDERS).reduce(
    (result, [placeholder, value]) => result.replaceAll(placeholder, value),
    text,
  );
}

function extractTitle(
  frontmatter: Frontmatter,
  body: string,
): { title: string; heading?: string; bodyWithoutTitle: string } {
  const match = body.match(/^# (.+?)(?:\s*\{#.*\})?$/m);
  const title = frontmatter.title ?? match?.[1];
  if (typeof title !== "string") {
    throw new Error(`Missing a title: ${body.slice(0, 100)}`);
  }
  const isTitleHeading = match && !body.slice(0, match.index).includes("```");
  return isTitleHeading
    ? {
        title,
        heading: match[1].replaceAll("`", ""),
        bodyWithoutTitle: body.replace(match[0], ""),
      }
    : { title, bodyWithoutTitle: body };
}

function estimateReadingTime(body: string): number {
  const WORDS_PER_MINUTE = 200;
  return Math.ceil(body.split(/\s+/).length / WORDS_PER_MINUTE);
}

function readMarkdown(filePath: string): {
  frontmatter: Frontmatter;
  body: string;
} {
  const source = fs.readFileSync(filePath, "utf8");
  const match = source.match(/^---\n([\s\S]*?)\n---\n?/);
  return match
    ? { frontmatter: parseYaml(match[1]), body: source.slice(match[0].length) }
    : { frontmatter: {}, body: source };
}

function writeMarkdown(
  filePath: string,
  frontmatter: Frontmatter,
  body: string,
): void {
  writeFile(
    filePath,
    `---\n${stringifyYaml(frontmatter)}---\n\n${body.trim()}\n`,
  );
}

function writeFile(filePath: string, content: string): void {
  fs.mkdirSync(path.dirname(filePath), { recursive: true });
  fs.writeFileSync(filePath, content);
}

function listFiles(dir: string): string[] {
  return fs
    .readdirSync(dir, { recursive: true, withFileTypes: true })
    .filter((entry) => entry.isFile())
    .map((entry) => path.join(entry.parentPath, entry.name));
}

function listMarkdownFiles(dir: string): string[] {
  return listFiles(dir).filter(
    (p) =>
      /\.mdx?$/.test(p) &&
      !isPartial(p) &&
      !IGNORED_FILES.has(path.basename(p)),
  );
}

function isPartial(filePath: string): boolean {
  return /\/_[^/]+\.mdx?$/.test(filePath);
}

function getPartialPath(sourcePath: string): string {
  const relativePath = path.relative(webDir, sourcePath);
  return path.join(partialsDir, relativePath.replace(/\.mdx?$/, ".mdx"));
}

function reportUnresolvedLinks(): void {
  console.log(`Imported ${docs.length} docs.`);
  if (unresolvedLinks.length > 0) {
    console.warn(`Unresolved links:\n${unresolvedLinks.join("\n")}`);
  }
}

await main();
