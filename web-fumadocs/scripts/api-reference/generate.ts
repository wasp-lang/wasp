/*
Generates the API reference pages from the JSON output of TypeDoc: one page per
module, and one page per exported name.
*/
import * as fs from "node:fs";
import * as path from "node:path";
import { format } from "prettier";
import { type JSONOutput, ReflectionKind } from "typedoc";
import { stringify as stringifyYaml } from "yaml";
import { TypePrinter, getParameterName, isOptional } from "./type-printer.ts";

type Declaration = JSONOutput.DeclarationReflection;
type Signature = JSONOutput.SignatureReflection;
type Comment = JSONOutput.Comment;
type CommentPart = JSONOutput.CommentDisplayPart;

type ApiKind =
  | "class"
  | "component"
  | "enum"
  | "function"
  | "interface"
  | "type"
  | "variable";

interface ApiModule {
  /** The path that users import from, e.g. `wasp/client/auth`. */
  importPath: string;
  intro: CommentPart[];
  sections: ApiSection[];
  isPackage: boolean;
}

interface ApiSection {
  title: string;
  pages: ApiPage[];
}

/** Names that differ only in case share a page, e.g. `app` and `App`. */
interface ApiPage {
  name: string;
  url: string;
  symbols: Declaration[];
}

const API_URL = "/docs/api";
const REFERENCED_TYPES = "Referenced Types";
// Fumadocs leaves folders in parentheses out of the URL.
const REFERENCED_TYPES_DIR = "(referenced-types)";
const KIND_ORDER: ApiKind[] = [
  "component",
  "function",
  "variable",
  "class",
  "enum",
  "interface",
  "type",
];

/** Returns the URLs by name, e.g. `@wasp/spec#App.auth`. */
export async function generateApiReference(
  project: JSONOutput.ProjectReflection,
  outputDir: string,
  convertMarkdown: (markdown: string) => string,
): Promise<Map<string, string>> {
  const modules = collectModules(project);
  const urls = collectUrls(modules);
  const urlsByName = collectUrlsByName(modules, urls);
  const writePage = (filePath: string, content: string) =>
    writeFile(filePath, convertMarkdown(resolveAnchors(content, urlsByName)));
  fs.rmSync(outputDir, { recursive: true, force: true });

  for (const apiModule of modules) {
    const moduleDir = path.join(outputDir, apiModule.importPath);
    writePage(
      path.join(moduleDir, "index.mdx"),
      renderModulePage(apiModule, urls),
    );
    writeJson(path.join(moduleDir, "meta.json"), getModuleMeta(apiModule));

    for (const section of apiModule.sections) {
      const isReferenced = section.title === REFERENCED_TYPES;
      const sectionDir = isReferenced
        ? path.join(moduleDir, REFERENCED_TYPES_DIR)
        : moduleDir;
      if (isReferenced) {
        writeJson(path.join(sectionDir, "meta.json"), {
          title: "Referenced types",
          defaultOpen: false,
        });
      }
      for (const page of section.pages) {
        const renderer = new PageRenderer(page, apiModule, urls);
        writePage(
          path.join(sectionDir, `${page.name}.mdx`),
          await renderer.render(),
        );
      }
    }
  }

  writePage(path.join(outputDir, "index.mdx"), renderIndexPage(modules, urls));
  writeJson(path.join(outputDir, "meta.json"), {
    title: "API",
    root: true,
    pages: [
      "index",
      ...modules.flatMap(({ importPath, sections }) => {
        // Without its own names, a package only has an overview page.
        const hasOnlyModules = sections.length === 0;
        return hasOnlyModules
          ? [`---${importPath}---`, `${importPath}/index`]
          : [importPath];
      }),
    ],
  });
  return urlsByName;
}

/** Links written by hand in doc comments use the anchors of module pages, e.g. `errors#httperror`. */
function resolveAnchors(
  markdown: string,
  urlsByName: Map<string, string>,
): string {
  const urlsByAnchor = new Map(
    Array.from(urlsByName, ([name, url]) => [name.toLowerCase(), url]),
  );
  return markdown.replace(
    /\]\(\/docs\/api\/([^)#\s]+#[^)\s]+)\)/g,
    (link, anchor: string) => {
      const url = urlsByAnchor.get(anchor.toLowerCase());
      return url ? `](${url})` : link;
    },
  );
}

function collectUrlsByName(
  modules: ApiModule[],
  urls: Map<number, string>,
): Map<string, string> {
  const urlsByName = new Map<string, string>();
  for (const { importPath, sections } of modules) {
    urlsByName.set(importPath, `${API_URL}/${importPath}`);
    const symbols = sections.flatMap((s) => s.pages.flatMap((p) => p.symbols));
    for (const symbol of symbols) {
      const key = `${importPath}#${symbol.name}`;
      urlsByName.set(key, urls.get(symbol.id)!);
      for (const property of getProperties(symbol)) {
        urlsByName.set(`${key}.${property.name}`, urls.get(property.id)!);
      }
    }
  }
  return urlsByName;
}

function collectModules(project: JSONOutput.ProjectReflection): ApiModule[] {
  return (project.children ?? []).flatMap((packageReflection) => {
    const children = packageReflection.children ?? [];
    const submodules = children.filter((c) => c.kind === ReflectionKind.Module);
    return [
      createModule(packageReflection, packageReflection.name, true),
      ...submodules.map((submodule) =>
        createModule(
          submodule,
          `${packageReflection.name}/${submodule.name}`,
          false,
        ),
      ),
    ];
  });
}

function createModule(
  reflection: Declaration,
  importPath: string,
  isPackage: boolean,
): ApiModule {
  const symbols = (reflection.children ?? []).filter(
    (c) => c.kind !== ReflectionKind.Module,
  );
  const symbolById = new Map(symbols.map((s) => [s.id, s]));
  const pages = createPages(symbols, `${API_URL}/${importPath}`);
  const groups = (reflection.categories ?? reflection.groups ?? []).filter(
    (group) => group.title !== "Modules",
  );
  const sections = groups.map(({ title, children = [] }) => {
    const groupSymbols = new Set(children.map((id) => symbolById.get(id)));
    return {
      title,
      pages: pages
        .filter((page) => groupSymbols.has(page.symbols[0]))
        .toSorted((a, b) => a.name.localeCompare(b.name)),
    };
  });
  return {
    importPath,
    intro: reflection.readme ?? reflection.comment?.summary ?? [],
    sections: sections.filter((section) => section.pages.length > 0),
    isPackage,
  };
}

function createPages(symbols: Declaration[], moduleUrl: string): ApiPage[] {
  const functionNames = new Set(
    symbols
      .filter((s) => s.kind === ReflectionKind.Function)
      .map((s) => s.name.toLowerCase()),
  );
  const getPageKey = ({ name }: Declaration) => {
    const key = name.toLowerCase();
    const constructorName = key.replace(/config$/, "");
    return functionNames.has(constructorName) ? constructorName : key;
  };
  return Array.from(
    Map.groupBy(symbols, getPageKey).values(),
    (pageSymbols) => {
      const sorted = pageSymbols.toSorted(
        (a, b) =>
          KIND_ORDER.indexOf(getKind(a)) - KIND_ORDER.indexOf(getKind(b)),
      );
      const [{ name }] = sorted;
      return { name, url: `${moduleUrl}/${name}`, symbols: sorted };
    },
  );
}

/** Maps the TypeDoc IDs to URLs. */
function collectUrls(modules: ApiModule[]): Map<number, string> {
  const urls = new Map<number, string>();
  const pages = modules.flatMap((m) => m.sections.flatMap((s) => s.pages));
  for (const { url, symbols } of pages) {
    symbols.forEach((symbol, index) => {
      const symbolUrl = index === 0 ? url : `${url}#${getSymbolAnchor(symbol)}`;
      urls.set(symbol.id, symbolUrl);
      for (const signature of symbol.signatures ?? []) {
        urls.set(signature.id, symbolUrl);
      }
      for (const property of getProperties(symbol)) {
        urls.set(property.id, `${url}#${getPropertyAnchor(symbol, property)}`);
      }
    });
  }
  return urls;
}

class PageRenderer {
  readonly #page: ApiPage;
  readonly #module: ApiModule;
  readonly #urls: Map<number, string>;
  readonly #links: Record<string, string> = {};
  readonly #types = new TypePrinter((name, id) => {
    const url = this.#urls.get(id);
    if (url) this.#links[name] = url;
  });

  constructor(page: ApiPage, apiModule: ApiModule, urls: Map<number, string>) {
    this.#page = page;
    this.#module = apiModule;
    this.#urls = urls;
  }

  async render(): Promise<string> {
    const [mainSymbol, ...relatedSymbols] = this.#page.symbols;
    const blocks = [
      this.#renderImport(),
      await this.#renderSymbol(mainSymbol, 2),
    ];
    for (const symbol of relatedSymbols) {
      blocks.push(
        `## ${escapeMarkdown(getTitle(symbol))} [#${getSymbolAnchor(symbol)}]`,
        await this.#renderSymbol(symbol, 3),
      );
    }

    const comment = getComment(mainSymbol);
    return joinBlocks(
      renderFrontmatter({
        title: getTitle(mainSymbol),
        description: getPlainSummary(comment),
        api: {
          kind: getKind(mainSymbol),
          module: this.#module.importPath,
          experimental: hasModifier(comment, "@experimental"),
        },
      }),
      `export const links = ${JSON.stringify(this.#links)};`,
      ...blocks,
    );
  }

  #renderImport(): string {
    const importable = this.#page.symbols.filter(isImportable);
    if (importable.length === 0) return "";
    const isTypeOnly = importable.every(isTypeSymbol);
    const names = importable.map((symbol) =>
      isTypeSymbol(symbol) && !isTypeOnly ? `type ${symbol.name}` : symbol.name,
    );
    const keyword = isTypeOnly ? "import type" : "import";
    return renderCode(
      `${keyword} { ${names.join(", ")} } from "${this.#module.importPath}";`,
    );
  }

  async #renderSymbol(symbol: Declaration, level: number): Promise<string> {
    const comment = getComment(symbol);
    const signatures = getCallSignatures(symbol);
    const isFunction = signatures.length > 0;

    return joinBlocks(
      renderNotice(symbol),
      this.#renderText(comment?.summary),
      await this.#renderSignature(symbol),
      this.#renderExamples(comment, level),
      this.#renderTypeParameters(symbol, level),
      ...(isFunction
        ? signatures.map((s) => this.#renderCall(s, comment, level))
        : [this.#renderProperties(symbol, level)]),
      this.#renderSeeAlso(comment, level),
    );
  }

  async #renderSignature(symbol: Declaration): Promise<string> {
    const code = this.#printSymbol(symbol);
    if (!code) return "";
    const formatted = await format(code, { parser: "typescript" });
    return wrap("ApiLinks", renderCode(formatted.trim()));
  }

  #printSymbol(symbol: Declaration): string {
    const { name } = symbol;
    const typeParameters = this.#types.printTypeParameters(
      symbol.typeParameters,
    );
    switch (getKind(symbol)) {
      case "component":
      case "function":
        if (!symbol.signatures) {
          return `const ${name}: ${this.#types.print(symbol.type)};`;
        }
        return symbol.signatures
          .map((signature) => {
            const generics = this.#types.printTypeParameters(
              signature.typeParameters,
            );
            const parameters = this.#types.printParameters(
              this.#useConfigType(signature),
            );
            return `function ${name}${generics}${parameters}: ${this.#types.print(signature.type)};`;
          })
          .join("\n");
      case "variable":
        return hasProperties(symbol)
          ? ""
          : `const ${name}: ${this.#types.print(symbol.type)};`;
      case "type":
        return hasProperties(symbol)
          ? ""
          : `type ${name}${typeParameters} = ${this.#types.print(symbol.type)};`;
      case "interface":
        return this.#printExtendedTypes(
          symbol,
          `interface ${name}${typeParameters}`,
        );
      case "class":
        return this.#printExtendedTypes(
          symbol,
          `class ${name}${typeParameters}`,
        );
      case "enum":
        return "";
    }
  }

  #printExtendedTypes(symbol: Declaration, declaration: string): string {
    const extendedTypes = (symbol.extendedTypes ?? []).map((t) =>
      this.#types.print(t),
    );
    return extendedTypes.length > 0
      ? `${declaration} extends ${extendedTypes.join(", ")} {}`
      : "";
  }

  #renderExamples(comment: Comment | undefined, level: number): string {
    const examples = getBlockTags(comment, "@example");
    if (examples.length === 0) return "";
    const title = examples.length > 1 ? "Examples" : "Example";
    return joinBlocks(
      renderHeading(level, title),
      ...examples.map((content) => this.#renderText(content)),
    );
  }

  #renderTypeParameters(symbol: Declaration, level: number): string {
    const typeParameters =
      symbol.typeParameters ?? symbol.signatures?.[0]?.typeParameters ?? [];
    const documented = typeParameters.filter((t) => t.comment);
    if (documented.length === 0) return "";
    const items = documented.map((typeParameter) =>
      this.#renderListItem({
        name: typeParameter.name,
        type: typeParameter.type && this.#types.print(typeParameter.type),
        comment: typeParameter.comment,
      }),
    );
    return joinBlocks(
      renderHeading(level, "Type parameters"),
      wrap("ApiProperties", items.join("\n\n")),
    );
  }

  #renderCall(
    signature: Signature,
    symbolComment: Comment | undefined,
    level: number,
  ): string {
    const parameters = signature.parameters ?? [];
    const displayedParameters = this.#useConfigType(signature).parameters ?? [];
    const items = parameters.map((parameter, index) => {
      const nested = getTypeProperties(parameter.type);
      return this.#renderListItem({
        name: getParameterName(parameter),
        optional: isOptional(parameter),
        type: this.#types.print(displayedParameters[index].type),
        comment: parameter.comment,
        defaultValue: parameter.defaultValue,
        nested,
      });
    });
    const returns =
      getBlockTags(signature.comment, "@returns")[0] ??
      getBlockTags(symbolComment, "@returns")[0];

    return joinBlocks(
      items.length > 0 && renderHeading(level, "Parameters"),
      items.length > 0 && wrap("ApiProperties", items.join("\n\n")),
      returns && renderHeading(level, "Returns"),
      returns && this.#renderText(returns),
    );
  }

  /**
   * TypeDoc expands the config types of our constructors, so that it can list
   * their properties. This brings back the name, e.g. `AppConfig` for `app()`.
   */
  #useConfigType(signature: Signature): Signature {
    const configType = this.#page.symbols.find(
      ({ name }) =>
        name.toLowerCase() === `${this.#page.name.toLowerCase()}config`,
    );
    if (!configType) return signature;
    return {
      ...signature,
      parameters: signature.parameters?.map((parameter) =>
        getTypeProperties(parameter.type).length > 0
          ? {
              ...parameter,
              type: {
                type: "reference",
                name: configType.name,
                target: configType.id,
              },
            }
          : parameter,
      ),
    };
  }

  #renderProperties(symbol: Declaration, level: number): string {
    const isEnum = getKind(symbol) === "enum";
    const items = getProperties(symbol).map((p) => this.#renderProperty(p));
    if (items.length === 0) return "";
    return joinBlocks(
      renderHeading(level, isEnum ? "Members" : "Properties"),
      wrap(
        "ApiProperties",
        items.join("\n\n"),
        ` idPrefix="${getSymbolAnchor(symbol)}"`,
      ),
    );
  }

  #renderProperty(property: Declaration): string {
    if (property.kind === ReflectionKind.Constructor) {
      const [signature] = property.signatures!;
      return this.#renderListItem({
        name: "constructor",
        type: `new ${this.#types.printParameters(signature)}`,
        comment: signature.comment,
      });
    }
    const nested = getTypeProperties(property.type);
    return this.#renderListItem({
      name: property.name,
      optional: isOptional(property),
      type: nested.length > 0 ? "object" : this.#types.printMember(property),
      comment: getComment(property),
      defaultValue: property.defaultValue,
      nested,
    });
  }

  #renderListItem({
    name,
    optional = false,
    type,
    comment,
    defaultValue,
    nested = [],
  }: {
    name: string;
    optional?: boolean;
    type?: string;
    comment?: Comment;
    defaultValue?: string;
    nested?: Declaration[];
  }): string {
    const defaultText =
      this.#renderText(getBlockTags(comment, "@default")[0]) ||
      (defaultValue && defaultValue !== "..." && toInlineCode(defaultValue));
    const header = [
      `**${escapeMarkdown(name)}${optional ? "?" : ""}**`,
      type && toInlineCode(type),
      hasModifier(comment, "@experimental") && "_Experimental_",
      getBlockTags(comment, "@deprecated").length > 0 && "_Deprecated_",
    ];
    const seeAlso = getBlockTags(comment, "@see").map((content) =>
      this.#renderText(content),
    );
    const content = joinBlocks(
      header.filter(Boolean).join(" "),
      this.#renderText(getBlockTags(comment, "@deprecated")[0]),
      this.#renderText(comment?.summary),
      defaultText && `Default: ${unwrapCodeBlock(defaultText)}`,
      ...getBlockTags(comment, "@example").map((c) => this.#renderText(c)),
      seeAlso.length > 0 && `See: ${seeAlso.join(", ")}`,
      nested.length > 0 &&
        wrap(
          "ApiProperties",
          nested.map((p) => this.#renderProperty(p)).join("\n\n"),
          ` nested`,
        ),
    );
    return `- ${indent(content, 2).trimStart()}`;
  }

  #renderSeeAlso(comment: Comment | undefined, level: number): string {
    const items = getBlockTags(comment, "@see").map((content) =>
      this.#renderText(content),
    );
    if (items.length === 0) return "";
    const list = items.map((item) => `- ${indent(item, 2).trimStart()}`);
    return joinBlocks(renderHeading(level, "See also"), list.join("\n"));
  }

  #renderText(parts: CommentPart[] | undefined): string {
    return renderCommentParts(parts, this.#urls);
  }
}

function renderIndexPage(
  modules: ApiModule[],
  urls: Map<number, string>,
): string {
  const packages = modules.filter((m) => m.isPackage);
  const sections = packages.map((apiPackage) => {
    const packageModules = modules.filter(
      (m) =>
        !m.isPackage && m.importPath.startsWith(`${apiPackage.importPath}/`),
    );
    const listed = packageModules.length > 0 ? packageModules : [apiPackage];
    return joinBlocks(
      `## ${apiPackage.importPath}`,
      renderModuleIndex(listed, urls),
    );
  });
  return joinBlocks(renderFrontmatter({ title: "API Reference" }), ...sections);
}

function renderModulePage(
  apiModule: ApiModule,
  urls: Map<number, string>,
): string {
  const { importPath, intro, sections } = apiModule;
  const introText = renderCommentParts(intro, urls)
    .replace(/^# .*$/m, "")
    .trim();
  return joinBlocks(
    renderFrontmatter({
      title: importPath,
      description: getFirstSentence(toPlainText(introText)),
      sidebar_label: apiModule.isPackage ? "Overview" : importPath,
    }),
    introText,
    ...sections.map(({ title, pages }) =>
      joinBlocks(
        renderHeading(2, toSentenceCase(title)),
        wrap(
          "ApiIndex",
          pages.map((page) => renderIndexItem(page, urls)).join("\n"),
        ),
      ),
    ),
  );
}

function renderModuleIndex(
  modules: ApiModule[],
  urls: Map<number, string>,
): string {
  const items = modules.map(({ importPath, intro }) => {
    const text = renderCommentParts(intro, urls)
      .replace(/^# .*$/m, "")
      .trim();
    const link = `[${importPath}](${API_URL}/${importPath})`;
    return `- ${link}\n\n  ${getFirstSentence(text)}`;
  });
  return wrap("ApiIndex", items.join("\n\n"));
}

function renderIndexItem(page: ApiPage, urls: Map<number, string>): string {
  const [symbol] = page.symbols;
  const comment = getComment(symbol);
  const summary = getFirstSentence(renderCommentParts(comment?.summary, urls));
  const label = hasModifier(comment, "@experimental") ? " _Experimental_" : "";
  const title = escapeMarkdown(getTitle(symbol));
  return `- [${title}](${page.url})${label}\n\n  ${summary}`;
}

function getModuleMeta({ importPath, sections, isPackage }: ApiModule): object {
  return {
    title: importPath,
    defaultOpen: isPackage,
    pages: sections.flatMap((section) =>
      section.title === REFERENCED_TYPES
        ? [REFERENCED_TYPES_DIR]
        : [
            `---${toSentenceCase(section.title)}---`,
            ...section.pages.map((page) => page.name),
          ],
    ),
  };
}

function getKind(symbol: Declaration): ApiKind {
  if (hasModifier(getComment(symbol), "@component")) return "component";
  switch (symbol.kind) {
    case ReflectionKind.Class:
      return "class";
    case ReflectionKind.Enum:
      return "enum";
    case ReflectionKind.Function:
      return "function";
    case ReflectionKind.Interface:
      return "interface";
    case ReflectionKind.TypeAlias:
      return "type";
    case ReflectionKind.Variable:
      return "variable";
    default:
      throw new Error(`Unsupported kind of ${symbol.name}: ${symbol.kind}`);
  }
}

function getTitle(symbol: Declaration): string {
  switch (getKind(symbol)) {
    case "component":
      return `<${symbol.name}>`;
    case "function":
      return `${symbol.name}()`;
    default:
      return symbol.name;
  }
}

function isTypeSymbol(symbol: Declaration): boolean {
  return ["interface", "type"].includes(getKind(symbol));
}

function isImportable(symbol: Declaration): boolean {
  return !isReferencedType(symbol) && !isPlaceholder(symbol);
}

function isReferencedType(symbol: Declaration): boolean {
  const [group] = getBlockTags(symbol.comment, "@group");
  return group !== undefined && toRawText(group) === REFERENCED_TYPES;
}

function isPlaceholder(symbol: Declaration): boolean {
  return hasModifier(getComment(symbol), "@placeholder");
}

function renderNotice(symbol: Declaration): string {
  const [deprecation] = getBlockTags(getComment(symbol), "@deprecated");
  if (deprecation) {
    return `:::warning[Deprecated]\n${toRawText(deprecation)}\n:::`;
  }
  if (isPlaceholder(symbol)) {
    return `:::note[Placeholder]\nYou can't import this name. Wasp generates the real exports from your Wasp Spec. This page documents their general type.\n:::`;
  }
  if (isReferencedType(symbol)) {
    return `:::note\nYou can't import this type. It's here because other types use it.\n:::`;
  }
  return "";
}

function getSymbolAnchor(symbol: Declaration): string {
  return isTypeSymbol(symbol)
    ? `${symbol.name.toLowerCase()}-type`
    : symbol.name.toLowerCase();
}

function getPropertyAnchor(symbol: Declaration, property: Declaration): string {
  return `${getSymbolAnchor(symbol)}-${property.name.toLowerCase()}`;
}

function getCallSignatures(symbol: Declaration): Signature[] {
  if (symbol.signatures) return symbol.signatures;
  const isObject = getProperties(symbol).length > 0;
  return symbol.type?.type === "reflection" && !isObject
    ? (symbol.type.declaration.signatures ?? [])
    : [];
}

function hasProperties(symbol: Declaration): boolean {
  return getProperties(symbol).length > 0;
}

function getProperties(symbol: Declaration): Declaration[] {
  return symbol.children ?? getTypeProperties(symbol.type);
}

function getTypeProperties(
  type: JSONOutput.SomeType | undefined,
): Declaration[] {
  const isPlainObject =
    type?.type === "reflection" && !type.declaration.signatures;
  return isPlainObject ? (type.declaration.children ?? []) : [];
}

function getComment(symbol: Declaration): Comment | undefined {
  const signature = symbol.signatures?.[0] ?? symbol.getSignature;
  return signature?.comment ?? symbol.comment;
}

function getBlockTags(
  comment: Comment | undefined,
  tag: `@${string}`,
): CommentPart[][] {
  return (comment?.blockTags ?? [])
    .filter((blockTag) => blockTag.tag === tag)
    .map((blockTag) => blockTag.content);
}

function hasModifier(comment: Comment | undefined, tag: `@${string}`): boolean {
  return comment?.modifierTags?.includes(tag) ?? false;
}

function renderCommentParts(
  parts: CommentPart[] = [],
  urls: Map<number, string>,
): string {
  const text = parts.map((part) => {
    switch (part.kind) {
      case "code":
        return addCodeTitle(part.text);
      case "inline-tag":
        return renderLink(part, urls);
      default:
        return escapeMdx(part.text);
    }
  });
  return removeHtmlComments(text.join(""))
    .replaceAll("](https://wasp.sh/docs", "](/docs")
    .trim();
}

function removeHtmlComments(markdown: string): string {
  return markdown.replace(/\\?<!--.*?-->/gs, "");
}

function renderLink(
  part: JSONOutput.InlineTagDisplayPart,
  urls: Map<number, string>,
): string {
  const label =
    part.tag === "@linkcode" ? toInlineCode(part.text) : escapeMdx(part.text);
  const url =
    typeof part.target === "number" ? urls.get(part.target) : part.target;
  return typeof url === "string" ? `[${label}](${url})` : label;
}

/** Turns a file path in the first line of an example into the title of the code block. */
function addCodeTitle(code: string): string {
  return code.replace(
    /^```(\w+)\n\/\/ ([\w./-]+\.\w+)\n+/,
    '```$1 title="$2"\n',
  );
}

function getPlainSummary(comment: Comment | undefined): string | undefined {
  const text = toRawText(comment?.summary ?? []);
  return getFirstSentence(toPlainText(text)) || undefined;
}

function toRawText(parts: CommentPart[]): string {
  return parts.map((part) => part.text).join("");
}

function toPlainText(markdown: string): string {
  return markdown
    .replace(/\[([^\]]+)\]\([^)]+\)/g, "$1")
    .replace(/[`\\]|\b_|_\b/g, "");
}

function getFirstSentence(text: string): string {
  const [paragraph] = text.split("\n\n");
  const singleLine = paragraph.replace(/\s+/g, " ").trim();
  const sentence = singleLine.match(
    /^.*?[^.](?<!e\.g|i\.e|etc)\.(?=\s+[A-Z`[]|$)/,
  );
  return (sentence?.[0] ?? singleLine).replace(/:$/, ".");
}

function renderFrontmatter(frontmatter: object): string {
  return `---\n${stringifyYaml(frontmatter).trim()}\n---`;
}

function renderHeading(level: number, text: string): string {
  return `${"#".repeat(level)} ${text}`;
}

function renderCode(code: string): string {
  return `\`\`\`ts\n${code}\n\`\`\``;
}

function wrap(component: string, content: string, attributes = ""): string {
  const links = component === "ApiIndex" ? "" : " links={links}";
  return `<${component}${links}${attributes}>\n\n${content}\n\n</${component}>`;
}

function toInlineCode(code: string): string {
  const fence = code.includes("`") ? "``" : "`";
  const padding = fence.length > 1 ? " " : "";
  return `${fence}${padding}${code}${padding}${fence}`;
}

/** Shows short values inline, even if they are written as code blocks. */
function unwrapCodeBlock(markdown: string): string {
  const singleLine = markdown.match(/^```\w*\n(.+)\n```$/);
  return singleLine ? toInlineCode(singleLine[1]) : markdown;
}

function escapeMdx(text: string): string {
  return text.replace(/[{<]/g, "\\$&");
}

function escapeMarkdown(text: string): string {
  return text.replace(/[{<_*]/g, "\\$&");
}

function toSentenceCase(title: string): string {
  const [first, ...rest] = title.split(" ");
  const isProductName = first === "Wasp";
  return isProductName
    ? title
    : [first, ...rest.map((w) => w.toLowerCase())].join(" ");
}

function indent(text: string, size: number): string {
  return text.replace(/^(?=.)/gm, " ".repeat(size));
}

function joinBlocks(...blocks: (string | false | undefined)[]): string {
  return blocks.filter(Boolean).join("\n\n");
}

function writeJson(filePath: string, content: object): void {
  writeFile(filePath, JSON.stringify(content, null, 2));
}

function writeFile(filePath: string, content: string): void {
  if (fs.existsSync(filePath)) {
    throw new Error(`Two API pages have the same path: ${filePath}`);
  }
  fs.mkdirSync(path.dirname(filePath), { recursive: true });
  fs.writeFileSync(filePath, `${content}\n`);
}
