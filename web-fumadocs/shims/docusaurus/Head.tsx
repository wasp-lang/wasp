import type { ReactNode } from "react";

// React moves the metadata tags to the document head by itself.
export default function Head({ children }: { children: ReactNode }) {
  return children;
}
