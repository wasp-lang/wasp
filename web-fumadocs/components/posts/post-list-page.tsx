import { type PostSource, getPostsByDate } from "@/lib/posts";
import { FeaturedPost, PostGrid } from "./post-list";

export function PostListPage({
  source,
  heading,
}: {
  source: PostSource;
  heading: string;
}) {
  const posts = getPostsByDate(source);
  const featuredPost =
    posts.find((post) => post.data.can_be_featured) ?? posts[0];

  return (
    <>
      <FeaturedPost post={featuredPost} heading={heading} />
      <PostGrid posts={posts} />
    </>
  );
}
