import { getMDXComponents } from "@/components/mdx";
import { type Author, type Post, getAuthors, getTagSlug } from "@/lib/posts";
import { SITE_URL, getEditUrl } from "@/lib/site";
import Link from "fumadocs-core/link";
import { InlineTOC } from "fumadocs-ui/components/inline-toc";
import {
  DocsBody,
  EditOnGitHub,
  MarkdownCopyButton,
  ViewOptionsPopover,
} from "fumadocs-ui/layouts/docs/page";
import type { Metadata } from "next";

const dateFormatter = new Intl.DateTimeFormat("en", {
  dateStyle: "long",
  timeZone: "UTC",
});

export async function PostPage({ post }: { post: Post }) {
  const { body: MDX, toc } = await post.data.load();
  const authors = getAuthors(post);
  const markdownUrl = `${post.url}.md`;

  return (
    <article className="mx-auto flex w-full max-w-3xl flex-col gap-6 px-4 py-12">
      <script
        type="application/ld+json"
        dangerouslySetInnerHTML={{
          __html: JSON.stringify(getStructuredData(post, authors)),
        }}
      />
      <h1 className="font-body text-3xl font-semibold">{post.data.title}</h1>
      <p className="text-fd-muted-foreground text-sm">
        {dateFormatter.format(post.data.date)} · {post.data.readingTime} min
        read
      </p>
      <div className="flex flex-wrap gap-6">
        {authors.map((author) => (
          <AuthorByline key={author.name} author={author} />
        ))}
      </div>
      <div className="flex items-center gap-2 border-b pb-4">
        <MarkdownCopyButton markdownUrl={markdownUrl} />
        <ViewOptionsPopover
          markdownUrl={markdownUrl}
          githubUrl={getEditUrl(post.data.editPath)}
        />
      </div>
      {toc.length > 0 && <InlineTOC items={toc} />}
      <DocsBody>
        <MDX components={getMDXComponents()} />
      </DocsBody>
      <PostTags post={post} />
      <EditOnGitHub href={getEditUrl(post.data.editPath)} />
    </article>
  );
}

export function getPostMetadata(post: Post): Metadata {
  const { title, title_meta, description, image, date } = post.data;
  return {
    title: title_meta ?? title,
    description,
    alternates: {
      canonical: post.url,
      types: { "text/markdown": `${post.url}.md` },
    },
    openGraph: {
      type: "article",
      title,
      description,
      images: image,
      publishedTime: date.toISOString(),
    },
  };
}

function AuthorByline({ author }: { author: Author }) {
  return (
    <Link href={author.url} className="flex items-center gap-3">
      <img
        src={author.image_url}
        alt=""
        className="size-10 rounded-full object-cover"
      />
      <span className="text-sm">
        <span className="block font-semibold">{author.name}</span>
        <span className="text-fd-muted-foreground">{author.title}</span>
      </span>
    </Link>
  );
}

function PostTags({ post }: { post: Post }) {
  const isBlogPost = post.url.startsWith("/blog/");
  if (!isBlogPost) {
    return null;
  }

  return (
    <div className="flex flex-wrap gap-2 text-sm">
      {post.data.tags.map((tag) => (
        <Link
          key={tag}
          href={`/blog/tags/${getTagSlug(tag)}`}
          className="hover:bg-fd-accent border px-2 py-0.5"
        >
          {tag}
        </Link>
      ))}
    </div>
  );
}

function getStructuredData(post: Post, authors: Author[]) {
  return {
    "@context": "https://schema.org",
    "@type": "BlogPosting",
    headline: post.data.title,
    description: post.data.description,
    image: new URL(post.data.image, SITE_URL).toString(),
    datePublished: post.data.date.toISOString(),
    url: `${SITE_URL}${post.url}`,
    author: authors.map(({ name, url }) => ({ "@type": "Person", name, url })),
    publisher: { "@id": `${SITE_URL}/#organization` },
  };
}
