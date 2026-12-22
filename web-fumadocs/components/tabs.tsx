import {
  TabsContent,
  TabsList,
  Tabs as TabsRoot,
  TabsTrigger,
} from "fumadocs-ui/components/tabs";
import {
  Children,
  type ReactElement,
  type ReactNode,
  isValidElement,
} from "react";

interface TabItemProps {
  value: string;
  label?: string;
  children: ReactNode;
}

interface TabsProps {
  groupId?: string;
  /** Shows all the tabs next to each other when there is enough space. */
  sideBySide?: boolean;
  children: ReactNode;
}

/** Lets the content keep the Docusaurus `<Tabs>` and `<TabItem>` syntax. */
export function Tabs({ groupId, sideBySide = false, children }: TabsProps) {
  const items = sortTypeScriptFirst(
    Children.toArray(children).filter(isTabItem),
  );

  if (sideBySide) {
    return <SideBySide items={items} />;
  }

  return (
    <TabsRoot
      groupId={groupId}
      persist={groupId !== undefined}
      defaultValue={getDefaultValue(items)}
    >
      <TabsList>
        {items.map(({ props }) => (
          <TabsTrigger key={props.value} value={props.value}>
            {getLabel(props)}
          </TabsTrigger>
        ))}
      </TabsList>
      {children}
    </TabsRoot>
  );
}

export function TabItem({ value, children }: TabItemProps) {
  return <TabsContent value={value}>{children}</TabsContent>;
}

function SideBySide({ items }: { items: ReactElement<TabItemProps>[] }) {
  return (
    <div className="my-4 grid gap-4 *:min-w-0 lg:grid-cols-2">
      {items.map(({ props }) => (
        <div key={props.value} className="prose-no-margin">
          <p className="mb-2 text-sm font-medium">{getLabel(props)}</p>
          {props.children}
        </div>
      ))}
    </div>
  );
}

function isTabItem(node: ReactNode): node is ReactElement<TabItemProps> {
  return isValidElement<TabItemProps>(node) && "value" in node.props;
}

function getLabel({ label, value }: TabItemProps): string {
  return label ?? value;
}

// Same order as the generated TypeScript and JavaScript tabs.
function sortTypeScriptFirst(
  items: ReactElement<TabItemProps>[],
): ReactElement<TabItemProps>[] {
  const isTypeScript = (item: ReactElement<TabItemProps>) =>
    item.props.value === "ts";
  return items.toSorted(
    (a, b) => Number(isTypeScript(b)) - Number(isTypeScript(a)),
  );
}

// Same default as the generated TypeScript and JavaScript tabs.
function getDefaultValue(items: ReactElement<TabItemProps>[]): string {
  const values = items.map(({ props }) => props.value);
  return values.includes("ts") ? "ts" : values[0];
}
