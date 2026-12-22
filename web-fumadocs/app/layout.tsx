import { SiteProvider } from "@/components/site-provider";
import { SITE_URL } from "@/lib/site";
import type { Metadata } from "next";
import type { ReactNode } from "react";
import "./global.css";

const FONTS_URL =
  "https://fonts.googleapis.com/css2?family=IBM+Plex+Sans:wght@300;400;500;600;700;800&family=JetBrains+Mono:wght@300;400;500;600;700;800&family=IBM+Plex+Mono:wght@300;400;500;600;700&display=swap";

export const metadata: Metadata = {
  metadataBase: new URL(SITE_URL),
  title: { default: "Wasp", template: "%s | Wasp" },
  icons: "/img/favicon.svg",
  openGraph: { siteName: "Wasp", images: "/img/wasp_twitter_cover.png" },
  twitter: { card: "summary_large_image" },
};

export default function RootLayout({ children }: { children: ReactNode }) {
  return (
    <html lang="en" suppressHydrationWarning>
      <head>
        <link rel="stylesheet" href={FONTS_URL} />
      </head>
      <body className="flex min-h-screen flex-col">
        <SiteProvider>{children}</SiteProvider>
      </body>
    </html>
  );
}
