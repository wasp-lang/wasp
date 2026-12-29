import type * as Preset from "@docusaurus/preset-classic";
import type { Config, DocusaurusConfig, RouteConfig } from "@docusaurus/types";
import { themes } from "prism-react-renderer";
import { getRedirects } from "./redirects";
import { SKIP_IN_MARKDOWN_DOCS_CLASS } from "./src/lib/constants";
import { COOKIE_SETTINGS_ATTRIBUTE } from "./src/lib/cookie-consent";
import {
  getLatestDocCanonicalPath,
  waspDslDocsVersions,
} from "./src/lib/old-docs-versions";
import cloudflareRedirects from "./src/plugins/cloudflare-redirects";
import { docusaurusPluginLlmFiles } from "./src/plugins/llm-files/docusaurus-plugin";
import autoImportTabs from "./src/remark/auto-import-tabs";
import autoJSCode from "./src/remark/auto-js-code";
import codeWithHole from "./src/remark/code-with-hole";
import fileExtSwitcher from "./src/remark/file-ext-switcher";
import fixAPILinks from "./src/remark/fix-api-links";
import partnerLinkParams, {
  type PartnerLinkParamsOptions,
} from "./src/remark/partner-link-params";
import searchAndReplace from "./src/remark/search-and-replace";

const lightCodeTheme = {
  ...themes.github,
  plain: { ...themes.github.plain, backgroundColor: "var(--wasp-code-bg)" },
};

const darkCodeTheme = {
  ...themes.dracula,
  plain: { ...themes.dracula.plain, backgroundColor: "var(--wasp-code-bg)" },
};

const includeCurrentVersion =
  process.env.DOCS_INCLUDE_CURRENT_VERSION === "true";
const isProduction = process.env.NODE_ENV === "production";

// Query params added to every link pointing at these domains. `source` tells
// partners which part of the site the visitor came from.
const getPartnerLinks = (source: string): PartnerLinkParamsOptions => ({
  rules: [
    {
      matcher: { hostname: "{(docs|blog|www).}?railway.(com|app)" },
      params: {
        utm_medium: "integration",
        utm_source: source,
        utm_campaign: "wasp",
      },
    },
    {
      matcher: { hostname: "{*.}?prisma.io" },
      params: {
        utm_source: "wasp",
        utm_medium: source,
        utm_campaign: "wasp_integration",
      },
    },
  ],
});

const config: Config = {
  title: "Wasp",
  tagline:
    "A framework for developing full-stack web apps with React, Node.js and less code.",
  // url, baseUrl, organizationName, projectName and trailingSlash are set according to the
  // instructions in https://docusaurus.io/docs/deployment#deploying-to-github-pages .
  url: "https://wasp.sh",
  baseUrl: "/", // Should be name of repo if hosted on Github Pages, but can be just '/' if custom domain is used.
  organizationName: "wasp-lang", // Should be GitHub org/user name if hosted on Github Pages.
  projectName: "wasp", // Should be repo name if hosted on Github Pages.
  trailingSlash: false,
  onBrokenLinks: "throw",
  onBrokenAnchors: "throw",
  favicon: "img/favicon.svg",
  themeConfig: {
    colorMode: {
      respectPrefersColorScheme: true,
    },

    // The swag survey. Shows on the docs only (see `src/theme/AnnouncementBar`),
    // and its classes are styled in `custom.css`.
    announcementBar: {
      id: "swag-survey",
      content: [
        '<a class="swag-bar-link" href="https://e44cy1h4s0q.typeform.com/to/EPJCwsMi" target="_blank" rel="noopener noreferrer">',
        "<span>",
        "<b>Have a Wasp app in production?</b>",
        '<span class="announcement-bar-hide-mobile"> We\'ll send you some swag.</span>',
        "</span>",
        '<span class="swag-bar-cta">Claim it →</span>',
        "</a>",
      ].join(""),
      // Set in `custom.css`, so that they can change in dark mode.
      backgroundColor: "var(--wasp-swag-bar-bg)",
      textColor: "var(--wasp-swag-bar-fg)",
      isCloseable: false,
    },

    imageZoom: {
      // Opt out any image with the `.no-default-zoom` class (used by our custom
      // Carousel + ImgGallery components, which have their own lightbox).
      selector: ".markdown img:not(.no-default-zoom)",
      // Optional medium-zoom options
      // see: https://www.npmjs.com/package/medium-zoom#options
      options: {
        // medium-zoom defaults to a white overlay, which shows through images
        // with transparent backgrounds. The overlay lives on <body>, so a CSS
        // variable resolves to the current theme's page background.
        background: "var(--ifm-background-color)",
      },
    },
    navbar: {
      title: "Wasp",
      logo: {
        alt: "Wasp logo",
        src: "img/wasp-logo.svg",
        href: "/",
      },
      items: [
        {
          type: "docSidebar",
          position: "left",
          sidebarId: "docs",
          label: "Docs",
          className: "navbar-item-docs navbar-item-outside",
        },
        {
          type: "docSidebar",
          position: "left",
          sidebarId: "api",
          label: "API",
        },
        {
          type: "docSidebar",
          position: "left",
          sidebarId: "guides",
          label: "Guides",
        },
        {
          type: "docsVersionDropdown",
          position: "left",
          className: "navbar-item-docs-version-dropdown",
        },
        {
          to: "blog",
          label: "Blog",
          position: "left",
        },
      ],
    },
    prism: {
      additionalLanguages: [
        "shell-session",
        "haskell",
        "markdown",
        "diff",
        "bash",
      ],
      theme: lightCodeTheme,
      darkTheme: darkCodeTheme,
    },
    footer: {
      style: "dark",
      links: [
        {
          title: "Docs",
          items: [
            {
              label: "Getting started",
              to: "docs",
            },
            {
              label: "Todo app tutorial",
              to: "docs/tutorial/create",
            },
          ],
        },
        {
          title: "Community",
          items: [
            {
              label: "Discord",
              href: "https://discord.gg/rzdnErX",
            },
          ],
        },
        {
          title: "More",
          items: [
            {
              label: "GitHub",
              href: "https://github.com/wasp-lang/wasp",
            },
            {
              label: "Contact",
              to: "docs/contact",
            },
            {
              html: `<button type="button" class="footer__link-item cookie-settings-button" ${COOKIE_SETTINGS_ATTRIBUTE}>Cookie settings</button>`,
            },
          ],
        },
      ],
      copyright: `Copyright © ${new Date().getFullYear()} Wasp.`,
    },
    algolia: {
      appId: "2EJBEYUJK0",
      apiKey: "b90c50ab126398470abd0efa5d397870",
      indexName: "wasp",
      // ContextualSearch is useful when you are doing versioning,
      // it searches only in v1 docs if you are searching from v1 docs.
      // Therefore we have it enabled, since we have multiple doc versions.
      contextualSearch: true,
    },
    image: "img/wasp_twitter_cover.png",
    metadata: [
      { name: "twitter:card", content: "summary_large_image" },
      { property: "og:site_name", content: "Wasp" },
      // The default. Blog posts set their own type ("article").
      { property: "og:type", content: "website" },
    ],
  } as Preset.ThemeConfig,
  presets: [
    [
      "@docusaurus/preset-classic",
      {
        docs: {
          sidebarPath: "./sidebars.ts",
          sidebarCollapsible: true,
          editUrl: "https://github.com/wasp-lang/wasp/edit/release/web",
          remarkPlugins: [
            autoJSCode,
            autoImportTabs,
            fileExtSwitcher,
            searchAndReplace,
            codeWithHole,
            fixAPILinks,
            [partnerLinkParams, getPartnerLinks("docs")],
          ],

          // ------ Configuration for multiple docs versions ------ //

          // "current" docs (under /docs) are in-progress docs, so we show them only in development.
          includeCurrentVersion,
          // In development, we want "current" docs to be the default docs (served at /docs),
          // to make it easier for us a bit. Otherwise, by default, the latest versioned docs
          // will be served under /docs.
          lastVersion: includeCurrentVersion ? "current" : undefined,

          // Uncomment line below to build and show only current docs, for faster build times
          // during development, if/when needed.
          // onlyIncludeVersions: includeCurrentVersion ? ["current"] : undefined,

          // "versions" option here enables us to customize each version of docs individually,
          // and there are also other options if we ever need to customize versioned docs further.
          versions: {
            // We provide config for `current` only during development because otherwise
            // we don't even build them (due to includeCurrentVersion above), so this config
            // would cause error in that case.
            ...(includeCurrentVersion
              ? {
                  current: {
                    label: "Next", // Label shown in the documentation to address this version of docs.
                    noIndex: true, // these are un-released docs, we don't want search engines indexing them.
                  },
                }
              : {}),

            ...Object.fromEntries(
              waspDslDocsVersions.map((version) => [
                version,
                { noIndex: true },
              ]),
            ),

            // Configuration example:
            // "0.11.1": {
            //   path: "0.11.1",  // default, but can be anything.
            //   label: "0.11.1",  // default, but can be anything.
            //   banner: "unmaintained"
            //   // and more!
            // },
          },

          // ------------------------------------------------------ //
        },
        blog: {
          id: "blog",
          path: "./blog",
          routeBasePath: "blog",
          remarkPlugins: [[partnerLinkParams, getPartnerLinks("blog")]],
          blogTitle: "Wasp Blog: tutorials, updates and case studies",
          blogDescription:
            "The Wasp team writes tutorials, launch updates, case studies and engineering posts about Wasp and full-stack web development with React and Node.js.",
          showReadingTime: true,
          showLastUpdateTime: true,
          blogSidebarCount: "ALL",
          blogSidebarTitle: "All our posts",
          postsPerPage: "ALL",
          editUrl: "https://github.com/wasp-lang/wasp/edit/release/web",
          onUntruncatedBlogPosts: "throw",
          exclude: ["**/CLAUDE.md", "_wasp-intro.md"],
        },
        theme: {
          customCss: ["./src/css/custom.css"],
        },
        sitemap: {
          // A sitemap should list only canonical URLs, so we leave out the old
          // docs pages that point their canonical URL to the latest docs.
          async createSitemapItems({ defaultCreateSitemapItems, ...params }) {
            const items = await defaultCreateSitemapItems(params);
            // The routes list every page, also the `noindex` ones that have no
            // sitemap entry (e.g. the docs writing guide).
            const sitePaths = new Set(getRoutePaths(params.routes));
            return items.filter((item) => {
              const path = new URL(item.url).pathname;
              const keepsOwnCanonicalUrl =
                getLatestDocCanonicalPath(path, sitePaths) === undefined;
              return keepsOwnCanonicalUrl;
            });
          },
        },
      } as Preset.Options,
    ],
  ],
  scripts: getScripts(),
  clientModules: ["./src/clientModules/track.ts"],
  plugins: [
    "plugin-image-zoom",

    cloudflareRedirects({
      redirects: getRedirects({
        redirectCurrentVersionToCanonical: !includeCurrentVersion,
      }),
    }),

    [
      "@docusaurus/plugin-content-blog",
      {
        id: "resources",
        path: "./resources",
        routeBasePath: "resources",
        blogTitle: "Wasp Resources: guides, comparisons and opinions",
        blogDescription:
          "Guides, comparisons, research and opinions on full-stack web frameworks, to help you pick and use the right one.",
        authorsMapPath: "../blog/authors.yml",
        showReadingTime: true,
        showLastUpdateTime: true,
        blogSidebarCount: "ALL",
        blogSidebarTitle: "All resources",
        postsPerPage: "ALL",
        editUrl: "https://github.com/wasp-lang/wasp/edit/release/web",
        onUntruncatedBlogPosts: "throw",
      },
    ],
    async function tailwindPlugin() {
      return {
        name: "docusaurus-tailwindcss",
        configurePostCss(postcssOptions) {
          // Appends TailwindCSS and AutoPrefixer.
          postcssOptions.plugins.push(require("tailwindcss"));
          postcssOptions.plugins.push(require("autoprefixer"));
          return postcssOptions;
        },
      };
    },
    [
      "docusaurus-plugin-typedoc",
      {
        // docusaurus-plugin-typedoc options
        sidebar: { typescript: true },

        // typedoc-plugin-markdown options
        readme: "none", // Otherwise it will copy the `<repo>/README.md` file to the docs, which we don't want.
        name: "API Reference", // The title of the index page.

        router: "module",

        // Shows each package's and module's description on the landing pages.
        indexFormat: "table",

        // Renders object type declarations and type alias properties as tables
        // instead of stacked headings.
        typeDeclarationFormat: "table",
        typeAliasPropertiesFormat: "table",
        tableColumnSettings: {
          hideSources: true,
        },

        // Gives headings the same IDs that TypeDoc's links use. Otherwise
        // Docusaurus generates its own, which don't always match, e.g. when
        // two members share a name.
        useCustomAnchors: true,

        // Documents types that our packages reference but don't export, e.g.
        // the `@wasp/lib-sdk-core` types used in the Wasp SDK's signatures. The
        // theme plugin puts them in a "Referenced Types" group.
        plugin: [
          "typedoc-plugin-missing-exports",
          "./src/plugins/typedoc-wasp-theme.ts",
        ],
        theme: "wasp-markdown",

        // input packages
        entryPointStrategy: "packages",
        entryPoints: ["../packages/spec", "./sdk-api-docs"],

        // If you want to set an option to a specific package, you can create a
        // `typedoc.jsonc` file in that package's folder with the desired
        // options from
        // https://typedoc.org/documents/Options.Package_Options.html.
      },
    ],
    docusaurusPluginLlmFiles({
      skipElementInMarkdownDocsClass: SKIP_IN_MARKDOWN_DOCS_CLASS,
    }),
  ],
  themes: ["@docusaurus/theme-mermaid"],
  markdown: {
    mermaid: true,
    mdx1Compat: {
      admonitions: true,
      comments: true,
      headingIds: true,
    },
    hooks: {
      onBrokenMarkdownLinks: "warn",
    },
  },
  future: {
    v4: true,
  },
};

type DocusaurusScript = DocusaurusConfig["scripts"][number];

// None of these scripts needs consent. PostHog needs it, so it is not in this
// list: `src/lib/posthog.ts` loads it from npm and starts it after the consent
// check.
function getScripts(): DocusaurusScript[] {
  const sharedScripts: DocusaurusScript[] = [
    "/js/fix-multiple-trailing-slashes.js",
  ];

  const devOnlyScripts: DocusaurusScript[] = [];

  const prodOnlyScripts: DocusaurusScript[] = [
    "/scripts/plausible-queue.js",
    {
      // We are using Cloudflare Workers to proxy the Plausible script.
      // Plausible doesn't use cookies, so it can be loaded right away.
      src: "/waspara/wasp/script.js",
      defer: true,
      "data-domain": "wasp.sh",
      "data-api": "/waspara/wasp/event",
    },
  ];

  return [
    ...sharedScripts,
    ...(isProduction ? prodOnlyScripts : devOnlyScripts),
  ];
}

function getRoutePaths(routes: RouteConfig[]): string[] {
  return routes.flatMap((route) => [
    route.path,
    ...getRoutePaths(route.routes ?? []),
  ]);
}

export default config;
