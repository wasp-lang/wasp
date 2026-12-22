import { blogSource, resourcesSource } from "@/lib/posts";
import { SITE_URL } from "@/lib/site";
import { source } from "@/lib/source";
import type { MetadataRoute } from "next";

export const revalidate = false;

const STATIC_PATHS = [
  "/",
  "/vibe-coding",
  "/blog",
  "/resources",
  "/privacy-policy",
];

export default function sitemap(): MetadataRoute.Sitemap {
  const pages = [source, blogSource, resourcesSource].flatMap((s) =>
    s.getPages().map((page) => page.url),
  );
  return [...STATIC_PATHS, ...pages].map((path) => ({
    url: `${SITE_URL}${path}`,
  }));
}
