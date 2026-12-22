import { PostGrid } from "@/components/posts/post-list";
import { blogSource, getPostsByDate, getTagSlug } from "@/lib/posts";
import type { Metadata } from "next";

type Props = PageProps<"/blog/tags/[tag]">;

export default async function Page({ params }: Props) {
  const { tag } = await params;
  const posts = getPostsByDate(blogSource).filter((post) =>
    post.data.tags.map(getTagSlug).includes(tag),
  );

  return (
    <>
      <h1 className="font-body container mx-auto px-4 pt-12 text-3xl font-semibold">
        Posts tagged "{tag}"
      </h1>
      <PostGrid posts={posts} />
    </>
  );
}

export function generateStaticParams() {
  const tags = blogSource.getPages().flatMap((post) => post.data.tags);
  return [...new Set(tags.map(getTagSlug))].map((tag) => ({ tag }));
}

export async function generateMetadata({ params }: Props): Promise<Metadata> {
  const { tag } = await params;
  return { title: `Posts tagged "${tag}"` };
}
