import { LandingPage } from "@/components/landing";
import type { Metadata } from "next";

export const metadata: Metadata = {
  title: {
    absolute: "Wasp: full-stack TypeScript framework for React and Node.js",
  },
  description:
    "Wasp is a full-stack TypeScript framework wiring React, Node.js and Prisma together, with auth, jobs and deployment built in, like Rails or Laravel.",
  alternates: { canonical: "/" },
};

export default function Page() {
  return <LandingPage />;
}
