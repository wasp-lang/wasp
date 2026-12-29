import Head from "@docusaurus/Head";
import type { WrapperProps } from "@docusaurus/types";
import BlogArchivePage from "@theme-original/BlogArchivePage";
import type BlogArchivePageType from "@theme/BlogArchivePage";
import { type ReactNode } from "react";

type Props = WrapperProps<typeof BlogArchivePageType>;

// The archive (e.g. /blog/archive) only lists posts that have their own pages,
// so we keep it out of search results, like the tag pages in
// ../BlogTagsPostsPage.
export default function BlogArchivePageWrapper(props: Props): ReactNode {
  return (
    <>
      <Head>
        <meta name="robots" content="noindex, follow" />
      </Head>
      <BlogArchivePage {...props} />
    </>
  );
}
