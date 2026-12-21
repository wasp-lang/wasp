import Link from "@docusaurus/Link";
import clsx from "clsx";

const BLOG_POST_LINK = "/blog/2026/10/20/wasp-1-0-is-coming";

// A thin band above everything, with a small boxed link to the Wasp 1.0 post.
// It is separate from the announcement bars (the landing page's
// `Nav/Announcement` and Docusaurus's `announcementBar`), so both can show at
// once. Its height and colors are CSS variables in `custom.css`.
//
// `innerClassName` lines the link up with the logo of the navbar below.
export default function WaspV1Strip({
  innerClassName,
}: {
  innerClassName?: string;
}) {
  return (
    <div className="h-[var(--wasp-v1-strip-height)] bg-[var(--wasp-v1-strip-bg)] font-body text-[12px] font-semibold leading-[18px]">
      <div className={clsx("flex h-full items-center", innerClassName)}>
        <Link
          to={BLOG_POST_LINK}
          className={clsx(
            // Layout
            "group inline-flex items-center gap-[8px] whitespace-nowrap px-[8px]",
            // The box
            "border border-solid border-[var(--wasp-v1-strip-box-border)]",
            "bg-[var(--wasp-v1-strip-box-bg)]",
            "text-[var(--wasp-v1-strip-fg)] no-underline",
            // Hover: turns Wasp yellow
            "transition-colors duration-150",
            "hover:border-wasp-black hover:bg-wasp-yellow hover:text-wasp-black hover:no-underline",
          )}
        >
          {/* Shorter on phones */}
          <span>
            Wasp 1.0 is coming: follow{" "}
            <span className="max-sm:hidden">our progress</span>
            <span className="sm:hidden">along</span>
          </span>
          <span className="inline-block transition-transform duration-150 group-hover:translate-x-[2px]">
            →
          </span>
        </Link>
      </div>
    </div>
  );
}
