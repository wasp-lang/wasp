import { Card, Cards } from "fumadocs-ui/components/card";

export interface LinkInfo {
  title: string;
  description?: string;
  linkTo: string;
}

interface LinkGridProps {
  links: LinkInfo[];
  caption?: string;
}

export function LinkGrid({ links, caption }: LinkGridProps) {
  return (
    <>
      <Cards>
        {links.map(({ title, description, linkTo }) => (
          <Card
            key={linkTo}
            href={linkTo}
            title={title}
            description={description}
          />
        ))}
      </Cards>
      {caption && <p className="text-fd-muted-foreground text-sm">{caption}</p>}
    </>
  );
}
