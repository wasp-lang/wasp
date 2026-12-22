import { PostPage, getPostMetadata } from "@/components/posts/post-page";
import { type Post, blogSource } from "@/lib/posts";
import type { Metadata } from "next";
import { notFound } from "next/navigation";

type Props = PageProps<"/blog/[...slug]">;

export default async function Page(props: Props) {
  return <PostPage post={await getPost(props)} />;
}

export function generateStaticParams() {
  return blogSource.generateParams();
}

export async function generateMetadata(props: Props): Promise<Metadata> {
  return getPostMetadata(await getPost(props));
}

async function getPost({ params }: Props): Promise<Post> {
  const { slug } = await params;
  return blogSource.getPage(slug) ?? notFound();
}
