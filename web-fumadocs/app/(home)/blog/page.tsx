import { PostListPage } from "@/components/posts/post-list-page";
import { blogSource } from "@/lib/posts";
import type { Metadata } from "next";

export const metadata: Metadata = {
  title: "Wasp Blog: tutorials, updates and case studies",
  description:
    "The Wasp team writes tutorials, launch updates, case studies and engineering posts about Wasp and full-stack web development with React and Node.js.",
  alternates: {
    canonical: "/blog",
    types: { "application/rss+xml": "/blog/rss.xml" },
  },
};

export default function Page() {
  return <PostListPage source={blogSource} heading="Wasp Blog" />;
}
