import MDXComponents from "@theme-original/MDXComponents";
import TabItem from "@theme/TabItem";
import Tabs from "@theme/Tabs";
import { ApiAnchor } from "../components/ApiAnchor";
import InlinePackageManagerCommand from "../components/Commands/InlinePackageManagerCommand";
import InlineWaspCommand from "../components/Commands/InlineWaspCommand";
import PackageManagerCommandBlock from "../components/Commands/PackageManagerCommandBlock";
import WaspCommandBlock from "../components/Commands/WaspCommandBlock";

// Components that every docs page can use without importing them.
export default {
  ...MDXComponents,
  ApiAnchor,
  InlinePackageManagerCommand,
  InlineWaspCommand,
  PackageManagerCommandBlock,
  TabItem,
  Tabs,
  WaspCommandBlock,
};
