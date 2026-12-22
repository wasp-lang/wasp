import { ApiHeader } from "@/components/api/api-kind";
import { DocComments } from "@/components/doc-comments";
import { getMDXComponents } from "@/components/mdx";
import { getEditUrl } from "@/lib/site";
import { type DocsPageEntry, source } from "@/lib/source";
import {
  DocsBody,
  DocsPage,
  DocsTitle,
  EditOnGitHub,
  MarkdownCopyButton,
  ViewOptionsPopover,
} from "fumadocs-ui/layouts/notebook/page";
import type { Metadata } from "next";
import { notFound } from "next/navigation";

type Props = PageProps<"/docs/[[...slug]]">;

export default async function Page(props: Props) {
  const page = await getPage(props);
  const { body: MDX, toc } = await page.data.load();
  const { api, comments, editPath, heading, title } = page.data;
  const markdownUrl = `${page.url}.md`;
  const editUrl = editPath && getEditUrl(editPath);

  return (
    <DocsPage toc={toc}>
      <DocsTitle>{heading ?? title}</DocsTitle>
      <div className="mb-4 flex flex-wrap items-center gap-2">
        {api && <ApiHeader {...api} />}
        <MarkdownCopyButton markdownUrl={markdownUrl} />
        <ViewOptionsPopover markdownUrl={markdownUrl} githubUrl={editUrl} />
      </div>
      <DocsBody>
        <MDX components={getMDXComponents()} />
      </DocsBody>
      {editUrl && <EditOnGitHub href={editUrl} className="self-start" />}
      {comments && <DocComments docId={page.url.slice(1)} />}
    </DocsPage>
  );
}

export function generateStaticParams() {
  return source.generateParams();
}

export async function generateMetadata(props: Props): Promise<Metadata> {
  const page = await getPage(props);
  return {
    title: page.data.title,
    description: page.data.description,
    alternates: {
      canonical: page.url,
      types: { "text/markdown": `${page.url}.md` },
    },
  };
}

async function getPage({ params }: Props): Promise<DocsPageEntry> {
  const { slug } = await params;
  return source.getPage(slug) ?? notFound();
}
