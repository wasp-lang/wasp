import { Card, Cards } from "fumadocs-ui/components/card";
import { ImageZoom } from "fumadocs-ui/components/image-zoom";
import defaultMdxComponents from "fumadocs-ui/mdx";
import {
  Braces,
  Compass,
  ExternalLink,
  FileText,
  type LucideIcon,
} from "lucide-react";
import type { MDXComponents } from "mdx/types";
import type { ReactNode } from "react";
import { ApiLinks } from "./api/api-links";
import { ApiIndex, ApiProperties } from "./api/api-properties";
import { TabItem, Tabs } from "./tabs";

const CARD_KINDS = {
  guide: { label: "Guide", Icon: Compass },
  api: { label: "API reference", Icon: Braces },
  docs: { label: "Documentation", Icon: FileText },
  external: { label: "External", Icon: ExternalLink },
} satisfies Record<string, { label: string; Icon: LucideIcon }>;

type CardKind = keyof typeof CARD_KINDS;

interface CardLinkProps {
  to: string;
  kind?: CardKind;
  title: string;
  description: string;
}

export function getMDXComponents() {
  return {
    ...defaultMdxComponents,
    img: ImageZoom,
    Tabs,
    TabItem,
    Cards: CardGrid,
    CardLink,
    ApiIndex,
    ApiLinks,
    ApiProperties,
    TutorialAction,
  } satisfies MDXComponents;
}

function CardGrid({ children }: { children?: ReactNode }) {
  return <Cards className="my-4">{children}</Cards>;
}

function CardLink({ to, kind, title, description }: CardLinkProps) {
  return (
    <Card
      href={to}
      icon={kind && <CardKindLabel kind={kind} />}
      title={title}
      description={description}
      className="only:col-span-full"
    />
  );
}

function CardKindLabel({ kind }: { kind: CardKind }) {
  const { label, Icon } = CARD_KINDS[kind];
  return (
    <span className="flex items-center gap-1.5 text-xs font-medium">
      <Icon aria-hidden />
      {label}
    </span>
  );
}

// Only holds metadata for the Tutorial Actions Executor.
function TutorialAction({ children }: { children?: ReactNode }) {
  return children;
}
