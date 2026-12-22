import { type Post, getAuthors } from "@/lib/posts";
import Link from "fumadocs-core/link";

export function FeaturedPost({
  post,
  heading,
}: {
  post: Post;
  heading: string;
}) {
  return (
    <section className="bg-wasp-yellow text-wasp-black">
      <div className="container mx-auto px-4 py-10 lg:py-20">
        <h1 className="font-body mb-6 text-sm font-semibold tracking-wider uppercase">
          {heading}
        </h1>
        <Link
          href={post.url}
          className="hidden grid-cols-2 items-center gap-12 lg:grid"
        >
          <div>
            <PostByline post={post} />
            <h2 className="font-body my-6 text-4xl leading-tight">
              {post.data.title}
            </h2>
            <span className="bg-wasp-black px-3 py-1.5 text-white">
              Read more →
            </span>
          </div>
          <img src={post.data.image} alt="" className="object-cover" />
        </Link>
      </div>
    </section>
  );
}

export function PostGrid({ posts }: { posts: Post[] }) {
  return (
    <div className="container mx-auto grid gap-5 px-4 py-8 md:grid-cols-2 xl:grid-cols-3">
      {posts.map((post) => (
        <PostCard key={post.url} post={post} />
      ))}
    </div>
  );
}

function PostCard({ post }: { post: Post }) {
  return (
    <Link
      href={post.url}
      className="bg-fd-card hover:border-wasp-yellow-dark flex flex-col border transition-colors"
    >
      <img
        src={post.data.image}
        alt=""
        loading="lazy"
        className="aspect-video w-full object-cover"
      />
      <div className="flex grow flex-col gap-4 p-6">
        <PostByline post={post} />
        <h2 className="font-body grow text-xl">{post.data.title}</h2>
        <span className="text-fd-primary font-semibold">Read more →</span>
      </div>
    </Link>
  );
}

function PostByline({ post }: { post: Post }) {
  return (
    <span className="flex justify-between gap-4 text-xs font-semibold tracking-wider uppercase opacity-70">
      <span>By {getAuthors(post)[0].name}</span>
      <span>{post.data.readingTime} min read</span>
    </span>
  );
}
