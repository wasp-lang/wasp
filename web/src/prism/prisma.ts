import type * as PrismNamespace from "prismjs";

// Taken from the Prisma docs
export default function addPrismaLanguage(Prism: typeof PrismNamespace): void {
  Prism.languages.prisma = Prism.languages.extend("clike", {
    keyword: /\b(?:datasource|enum|generator|model|type|view)\b/,
    "type-class-name": /(\s+)[A-Z]\w+/, ///(\b)(\s+)[A-Z]\w+/
  });

  (
    Prism.languages.javascript["class-name"] as PrismNamespace.TokenObject[]
  )[0].pattern = /(\b(?:model|datasource|enum|generator|type)\s+)[\w.\\]+/;

  Prism.languages.insertBefore("prisma", "function", {
    annotation: {
      pattern: /(^|[^.])@+\w+/,
      lookbehind: true,
      alias: "punctuation",
    },
  });

  Prism.languages.insertBefore("prisma", "punctuation", {
    "type-args": /\b(?:references|fields|onDelete|onUpdate):/,
  });

  Prism.languages.insertBefore("prisma", "type-class-name", {
    "not-class": /\n(\s+)[A-Z]\w+/,
  });
}
