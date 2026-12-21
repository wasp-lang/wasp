// Embeds a standalone HTML file from `static/` (for example an interactive chart) in an MDX post.
import useBaseUrl from "@docusaurus/useBaseUrl";
import { type ReactNode, useEffect, useRef, useState } from "react";

interface HtmlEmbedProps {
  /** Where the HTML file is served from, relative to the site root. */
  src: string;
  /** Says what the embed is, for screen readers. */
  title: string;
  caption?: ReactNode;
  /** Height in pixels until the page inside has been measured. */
  initialHeight?: number;
}

export function HtmlEmbed({
  src,
  title,
  caption,
  initialHeight = 600,
}: HtmlEmbedProps) {
  const frame = useRef<HTMLIFrameElement>(null);
  const [height, setHeight] = useState(initialHeight);
  const page = useBaseUrl(src);

  // The file is served by this site, so the post can read the height of the
  // page inside and follow it as that page reflows.
  useEffect(() => {
    const iframe = frame.current;
    if (!iframe) return;
    let observer: ResizeObserver | undefined;

    const followHeight = () => {
      const view = iframe.contentWindow as (Window & typeof globalThis) | null;
      const root = view?.document.documentElement;
      // Before the file loads, the iframe holds an empty placeholder page.
      if (!view || !root || !view.document.body?.childElementCount) return;
      observer?.disconnect();
      // The iframe is as tall as the page inside, so that page never needs
      // scrollbars. One showing for a moment would change its width, and so
      // its height again.
      root.style.overflow = "hidden";
      observer = new view.ResizeObserver(() =>
        setHeight(Math.ceil(root.getBoundingClientRect().height)),
      );
      observer.observe(root);
    };

    // The iframe may have finished loading before this effect ran.
    followHeight();
    iframe.addEventListener("load", followHeight);
    return () => {
      iframe.removeEventListener("load", followHeight);
      observer?.disconnect();
    };
  }, []);

  return (
    <div className="figure-container">
      <figure>
        <iframe
          ref={frame}
          src={page}
          title={title}
          loading="lazy"
          style={{ width: "100%", height, border: 0, display: "block" }}
        />
        <figcaption
          className="image-caption"
          style={{
            fontStyle: "italic",
            opacity: 0.8,
            fontSize: "1.1rem",
            marginTop: "0.2em",
            textAlign: "center",
          }}
        >
          {caption} <a href={page}>Open it on its own page →</a>
        </figcaption>
      </figure>
    </div>
  );
}
