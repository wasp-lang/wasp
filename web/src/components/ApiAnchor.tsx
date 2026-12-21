import useBrokenLinks from "@docusaurus/useBrokenLinks";

// Docusaurus collects anchor IDs from headings and <li> elements, but not from
// raw `<a id="...">` elements like the ones TypeDoc emits inside Markdown tables.
export function ApiAnchor({ id }: { id?: string }) {
  useBrokenLinks().collectAnchor(id);
  return (
    <a
      id={id}
      style={{ scrollMarginTop: "calc(var(--ifm-navbar-height) + 1rem)" }}
    />
  );
}
