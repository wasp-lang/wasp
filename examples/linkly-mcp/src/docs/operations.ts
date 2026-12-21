// The docs tools' operations. Exposed only to MCP (`expose.client: false`).
import type { ReadDoc, SearchDocs } from "wasp/server/operations";
import { runOperation } from "../shared/waspErrors";
import type {
  DocOut,
  DocSearchResults,
  ReadDocInput,
  SearchDocsInput,
} from "./schemas";
import * as docs from "./service";

export const searchDocs: SearchDocs<SearchDocsInput, DocSearchResults> = (
  args,
) => runOperation(async () => docs.searchDocs(args));

export const readDoc: ReadDoc<ReadDocInput, DocOut> = (args) =>
  runOperation(async () => docs.readDoc(args));
