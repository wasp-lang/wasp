import { createMDX } from "fumadocs-mdx/next";
import path from "node:path";

const isProductionBuild = process.env.NODE_ENV === "production";

/** @type {import('next').NextConfig} */
const config = {
  reactStrictMode: true,
  images: { unoptimized: true },
  turbopack: {
    // We import components from `web/`.
    root: path.resolve(import.meta.dirname, ".."),
  },
  // The `build` script moves these files to their final URLs, so the rewrites
  // are only for development. Static export doesn't support them anyway.
  ...(isProductionBuild
    ? { output: "export" }
    : {
        rewrites: async () => [
          { source: "/:path*.md", destination: "/llms.mdx/:path*.md" },
          {
            source: "/:path*/llms-full.txt",
            destination: "/llms.mdx/:path*/llms-full.txt",
          },
          { source: "/llms.txt", destination: "/llms.mdx/llms.txt" },
          { source: "/llms-full.txt", destination: "/llms.mdx/llms-full.txt" },
        ],
      }),
};

export default createMDX()(config);
