import Link from "@docusaurus/Link";
import type { BlogPostFrontMatter } from "@docusaurus/plugin-content-blog";
import { useLocation } from "@docusaurus/router";
import BlogPostItem from "@theme/BlogPostItem";
import type { Props } from "@theme/BlogPostItems";
import { type ReactNode } from "react";
import { Placement, trackPlacementAttributes } from "../../lib/analytics";

// The main list pages get one H1 here, and the post titles below are H2.
// Tag and author pages render their own H1, so they get none here.
const LIST_PAGE_HEADINGS: Record<string, string | undefined> = {
  "/blog": "Wasp Blog",
  "/resources": "Wasp Resources",
};

// Each card shows the post title next to its cover image, so the image is
// decorative (`alt=""`). The link that covers the card has no text of its own,
// so it gets the title as its accessible name (`aria-label`).

const getReadingTimeStatement = (readingTimeFloat: number | undefined) =>
  readingTimeFloat !== undefined && Math.ceil(readingTimeFloat) + " min read";

// Our own front matter field, so the Docusaurus types don't know about it.
type FeaturableFrontMatter = BlogPostFrontMatter & {
  can_be_featured?: boolean;
};

const canBeFeatured = (frontMatter: FeaturableFrontMatter) =>
  frontMatter.can_be_featured !== false;

const getFeaturedItem = (items: Props["items"]) =>
  items.find((item) => canBeFeatured(item.content.frontMatter)) ?? items[0];

export default function BlogPostItems({
  items,
  component: BlogPostItemComponent = BlogPostItem,
}: Props): ReactNode {
  // TODO(matija): what if there are no items (blog posts)?
  const featuredItem = getFeaturedItem(items);
  const otherItems = items.filter((item) => item !== featuredItem);
  const cardItems = [featuredItem, ...otherItems];
  const { pathname } = useLocation();
  const listHeading = LIST_PAGE_HEADINGS[pathname.replace(/\/$/, "")];
  const coverImgSrc =
    featuredItem.content.frontMatter.image || "/img/blog/default-cover.png";

  return (
    <>
      <section
        className={`bg-yellow-500 py-6 lg:block lg:py-36 ${listHeading ? "" : "hidden"}`}
        {...trackPlacementAttributes(Placement.PostList)}
      >
        <div className={`container mx-auto lg:px-8`}>
          {listHeading && (
            <h1 className="mx-auto mb-0 max-w-2xl text-sm font-semibold uppercase tracking-wider text-neutral-800 lg:mb-6 lg:max-w-none">
              {listHeading}
            </h1>
          )}
          <article
            className={`relative hidden grid-cols-2 items-stretch gap-5 md:px-8 lg:grid lg:px-0`}
          >
            {/* Content - left col */}
            <div className="self-center lg:pr-16">
              <span
                className={`mb-6 flex items-center justify-between text-[11px] font-semibold uppercase tracking-wider text-neutral-600`}
              >
                <span>By {featuredItem.content.metadata.authors[0].name}</span>
                <div className="mx-2 h-px flex-1 bg-neutral-600/20"></div>
                <span>
                  {getReadingTimeStatement(
                    featuredItem.content.metadata.readingTime,
                  )}
                </span>
              </span>

              {/* Title */}
              <h2 className="text-4xl leading-tight text-neutral-800">
                {featuredItem.content.frontMatter.title}
              </h2>

              {/* Read more button */}
              <div className="mt-24">
                <span
                  className={`rounded-md bg-neutral-600 px-3 py-1.5 text-white`}
                >
                  <div className="group inline-flex items-center gap-1">
                    <span>Read more</span>
                    <span className="text-yellow-400">→</span>
                  </div>
                </span>
              </div>
            </div>

            {/* Image - right col */}
            <img
              loading="lazy"
              src={coverImgSrc}
              alt=""
              className={`mb-6 hidden rounded-2xl object-cover lg:flex`}
            />

            <Link
              to={featuredItem.content.metadata.permalink}
              aria-label={featuredItem.content.frontMatter.title}
              className="absolute inset-0 opacity-0"
            />
          </article>
        </div>
      </section>

      <section
        className="container mx-auto px-4 sm:px-6 md:px-8 lg:px-8"
        {...trackPlacementAttributes(Placement.PostList)}
      >
        <div className="mx-auto mb-8 mt-8 grid max-w-2xl grid-cols-1 gap-5 lg:-mt-12 lg:max-w-none lg:grid-cols-2 xl:grid-cols-3">
          {cardItems.map((item) => {
            const BlogPostContent = item.content;
            const coverImgSrc =
              item.content.frontMatter.image || "/img/blog/default-cover.png";

            return (
              <article
                key={item.content.metadata.permalink}
                className={`relative flex flex-col rounded-2xl border border-neutral-200/20 bg-[--custom-blog-card-background-color] p-8 shadow-sm shadow-yellow-500/25 transition-all hover:shadow-lg hover:shadow-yellow-500/25 ${item === featuredItem ? "lg:hidden" : ""}`}
              >
                {/* Image */}
                <img
                  loading="lazy"
                  src={coverImgSrc}
                  alt=""
                  className={`mb-6 aspect-[auto_16/9] h-auto w-full rounded-xl object-cover lg:-mx-6 lg:-mt-6 lg:aspect-auto lg:h-64 lg:w-auto lg:max-w-none`}
                />

                {/* Written by + time to read */}
                <span
                  className={`flex items-center text-[11px] font-semibold uppercase tracking-wider text-[--custom-blog-card-timestamp-color]`}
                >
                  <span className="truncate">
                    By {item.content.metadata.authors[0].name}
                  </span>
                  <div className="mx-2 h-px flex-1 bg-gray-200"></div>
                  <span>
                    {getReadingTimeStatement(item.content.metadata.readingTime)}
                  </span>
                </span>

                {/* Title */}
                <h2 className="my-4 h-28 text-xl">
                  {item.content.frontMatter.title}
                </h2>

                <p className="mb-0 mt-0 font-semibold text-yellow-600">
                  Read more →
                </p>

                <Link
                  to={item.content.metadata.permalink}
                  aria-label={item.content.frontMatter.title}
                  className="absolute inset-0 opacity-0"
                />
              </article>
            );

            /* This is what it looked like right after swizzle --eject.
            return (
              <BlogPostProvider
                key={BlogPostContent.metadata.permalink}
                content={BlogPostContent}>
                <BlogPostItemComponent>
                  <BlogPostContent />
                </BlogPostItemComponent>
              </BlogPostProvider>
            )
            */
          })}
        </div>
      </section>
    </>
  );
}
