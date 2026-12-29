import useBaseUrl from "@docusaurus/useBaseUrl";

interface VideoWithCaptionProps {
  source: string;
  caption?: string;
  alt?: string;
  width?: number | string;
  /** Plays by itself, without sound, and repeats, like a GIF. */
  loop?: boolean;
}

export function VideoWithCaption(props: VideoWithCaptionProps) {
  return (
    <div
      style={{ display: "flex", justifyContent: "center", margin: "1rem 0" }}
    >
      <figure style={{ width: "100%", maxWidth: props.width, margin: 0 }}>
        <video
          width="100%"
          controls
          autoPlay={props.loop}
          loop={props.loop}
          muted={props.loop}
          playsInline={props.loop}
          aria-label={props.alt}
        >
          <source src={useBaseUrl(props.source)} type="video/mp4" />
          {/* Also the link text in the Markdown version of the page. */}
          {props.alt}
        </video>
        {props.caption && (
          <figcaption
            className="image-caption"
            style={{
              fontStyle: "italic",
              opacity: 0.8,
              fontSize: "1.1rem",
              marginTop: "0.2em",
            }}
          >
            {props.caption}
          </figcaption>
        )}
      </figure>
    </div>
  );
}
