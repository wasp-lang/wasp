import type { ComponentProps } from "react";

type Props = ComponentProps<"img"> & {
  sources: { light: string; dark: string };
};

export default function ThemedImage({ sources, ...props }: Props) {
  return (
    <>
      <span className="dark:hidden">
        <img {...props} src={sources.light} />
      </span>
      <span className="hidden dark:inline">
        <img {...props} src={sources.dark} />
      </span>
    </>
  );
}
