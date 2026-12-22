import { baseOptions, blogLink, versionMenu } from "@/lib/layout.shared";
import { source } from "@/lib/source";
import { DocsLayout } from "fumadocs-ui/layouts/notebook";

export default function Layout({ children }: LayoutProps<"/docs">) {
  const { nav, ...options } = baseOptions();

  return (
    <DocsLayout
      {...options}
      nav={{ ...nav, mode: "top" }}
      links={[blogLink, versionMenu]}
      tabMode="navbar"
      sidebar={{ collapsible: false }}
      tree={source.getPageTree()}
    >
      {children}
    </DocsLayout>
  );
}
