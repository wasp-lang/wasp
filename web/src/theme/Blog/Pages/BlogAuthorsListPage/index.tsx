import Head from "@docusaurus/Head";
import type { WrapperProps } from "@docusaurus/types";
import BlogAuthorsListPage from "@theme-original/Blog/Pages/BlogAuthorsListPage";
import type BlogAuthorsListPageType from "@theme/Blog/Pages/BlogAuthorsListPage";
import { type ReactNode } from "react";

type Props = WrapperProps<typeof BlogAuthorsListPageType>;

// The list of authors (e.g. /blog/authors) has no content of its own, so we
// keep it out of search results, like the list of tags in
// ../../../BlogTagsListPage.
export default function BlogAuthorsListPageWrapper(props: Props): ReactNode {
  return (
    <>
      <Head>
        <meta name="robots" content="noindex, follow" />
      </Head>
      <BlogAuthorsListPage {...props} />
    </>
  );
}
