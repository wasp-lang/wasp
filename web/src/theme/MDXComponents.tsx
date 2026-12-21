import useBrokenLinks from "@docusaurus/useBrokenLinks";
import MDXComponents from "@theme-original/MDXComponents";

// Docusaurus collects anchor IDs from headings and <li> elements, but not from
// raw `<a id="...">` elements like the ones TypeDoc emits inside Markdown tables.
function ApiAnchor({ id }: { id?: string }) {
  useBrokenLinks().collectAnchor(id);
  return <a id={id} />;
}

export default {
  ...MDXComponents,
  ApiAnchor,
};
