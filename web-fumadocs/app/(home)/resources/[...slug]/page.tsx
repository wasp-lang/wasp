import { PostPage, getPostMetadata } from "@/components/posts/post-page";
import { type Post, resourcesSource } from "@/lib/posts";
import type { Metadata } from "next";
import { notFound } from "next/navigation";

type Props = PageProps<"/resources/[...slug]">;

export default async function Page(props: Props) {
  return <PostPage post={await getPost(props)} />;
}

export function generateStaticParams() {
  return resourcesSource.generateParams();
}

export async function generateMetadata(props: Props): Promise<Metadata> {
  return getPostMetadata(await getPost(props));
}

async function getPost({ params }: Props): Promise<Post> {
  const { slug } = await params;
  return resourcesSource.getPage(slug) ?? notFound();
}
