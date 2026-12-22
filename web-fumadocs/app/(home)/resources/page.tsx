import { PostListPage } from "@/components/posts/post-list-page";
import { resourcesSource } from "@/lib/posts";
import type { Metadata } from "next";

export const metadata: Metadata = {
  title: "Wasp Resources: guides, comparisons and opinions",
  description:
    "Guides, comparisons, research and opinions on full-stack web frameworks, to help you pick and use the right one.",
  alternates: { canonical: "/resources" },
};

export default function Page() {
  return <PostListPage source={resourcesSource} heading="Wasp Resources" />;
}
