import { SiteFooter } from "@/components/landing";
import { baseOptions, blogLink, docsLinks } from "@/lib/layout.shared";
import { HomeLayout } from "fumadocs-ui/layouts/home";
import type { ReactNode } from "react";

export default function Layout({ children }: { children: ReactNode }) {
  return (
    <>
      <HomeLayout {...baseOptions()} links={[...docsLinks, blogLink]}>
        {children}
      </HomeLayout>
      <div className="landing-page">
        <SiteFooter />
      </div>
    </>
  );
}
