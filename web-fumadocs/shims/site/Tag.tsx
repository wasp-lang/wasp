import type { CSSProperties, ReactNode } from "react";

interface TagProps {
  color: string;
  children: ReactNode;
}

export function Tag({ color, children }: TagProps) {
  return (
    <span className="tag" style={{ "--tag-color": color } as CSSProperties}>
      {children}
    </span>
  );
}

export function Internal() {
  return <Tag color="#0b62f5">internal</Tag>;
}

export function Required() {
  return <Tag color="#f59e0b">required</Tag>;
}

export function Optional() {
  return <Tag color="#08c47e">optional</Tag>;
}
