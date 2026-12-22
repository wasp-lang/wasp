import { getMDXComponents } from "@/components/mdx";
import PrivacyPolicy, { frontmatter } from "@/content/pages/privacy-policy.mdx";
import { DocsBody } from "fumadocs-ui/layouts/docs/page";

export const metadata = { title: "Privacy policy" };

export default function Page() {
  return (
    <article className="mx-auto w-full max-w-3xl px-4 py-12">
      <h1 className="font-body mb-6 text-3xl font-semibold">
        {frontmatter.title}
      </h1>
      <DocsBody>
        <PrivacyPolicy components={getMDXComponents()} />
      </DocsBody>
    </article>
  );
}
