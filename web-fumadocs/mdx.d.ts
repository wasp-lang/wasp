declare module "*.mdx" {
  import type { MDXContent } from "mdx/types";

  export const frontmatter: { title: string };
  const content: MDXContent;
  export default content;
}
