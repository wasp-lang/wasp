import { VibeCodingPage } from "@/components/landing";
import type { Metadata } from "next";

export const metadata: Metadata = {
  title: { absolute: "Wasp: The Framework Built for Vibe Coding" },
  description:
    "Wasp keeps your AI coding agents on track and handles complex features, so pros and first-time builders can vibe code real full-stack apps.",
  alternates: { canonical: "/vibe-coding" },
};

export default function Page() {
  return <VibeCodingPage />;
}
