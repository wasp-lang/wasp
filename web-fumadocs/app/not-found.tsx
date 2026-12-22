import { buttonVariants } from "fumadocs-ui/components/ui/button";
import type { Metadata } from "next";
import Link from "next/link";
import HomeLayout from "./(home)/layout";

export const metadata: Metadata = { title: "Page not found" };

export default function NotFound() {
  return (
    <HomeLayout>
      <main className="flex flex-1 flex-col items-center justify-center gap-4 px-4 py-32 text-center">
        <h1 className="font-body text-3xl font-bold">Page not found</h1>
        <p className="text-fd-muted-foreground">
          We couldn't find the page you were looking for.
        </p>
        <Link href="/docs" className={buttonVariants({ variant: "primary" })}>
          Go to the docs
        </Link>
      </main>
    </HomeLayout>
  );
}
