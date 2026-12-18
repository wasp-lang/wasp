import InlineWaspCommand from "@site/src/components/Commands/InlineWaspCommand";
import PackageManagerCommandBlock from "@site/src/components/Commands/PackageManagerCommandBlock";
import WaspCommandBlock from "@site/src/components/Commands/WaspCommandBlock";
import MDXComponents from "@theme-original/MDXComponents";
import TabItem from "@theme/TabItem";
import Tabs from "@theme/Tabs";

// Components that every docs page can use without importing them.
export default {
  ...MDXComponents,
  InlineWaspCommand,
  PackageManagerCommandBlock,
  TabItem,
  Tabs,
  WaspCommandBlock,
};
