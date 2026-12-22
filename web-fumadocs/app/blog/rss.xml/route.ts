import { type Post, blogSource, getPostsByDate } from "@/lib/posts";
import { SITE_URL } from "@/lib/site";

export const revalidate = false;

export function GET(): Response {
  const items = getPostsByDate(blogSource).map(renderItem).join("\n");
  const feed = `<?xml version="1.0" encoding="utf-8"?>
<rss version="2.0">
<channel>
<title>Wasp Blog</title>
<link>${SITE_URL}/blog</link>
<description>Tutorials, updates and case studies</description>
${items}
</channel>
</rss>`;
  return new Response(feed, {
    headers: { "Content-Type": "application/rss+xml" },
  });
}

function renderItem({ url, data }: Post): string {
  return `<item>
<title>${escapeXml(data.title)}</title>
<link>${SITE_URL}${url}</link>
<guid>${SITE_URL}${url}</guid>
<pubDate>${data.date.toUTCString()}</pubDate>
<description>${escapeXml(data.description ?? "")}</description>
</item>`;
}

function escapeXml(text: string): string {
  return text
    .replaceAll("&", "&amp;")
    .replaceAll("<", "&lt;")
    .replaceAll(">", "&gt;");
}
