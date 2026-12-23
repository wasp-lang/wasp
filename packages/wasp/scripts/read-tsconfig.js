import { readTsConfig } from "@wasp/sdk-core/node/sdk";
import * as path from "node:path";
import { argv, cwd } from "node:process";

// Run from the project dir, with the tsconfig's path as the last argument.
const tsConfigFile = path.resolve(argv.at(-1));
console.log(JSON.stringify(readTsConfig(tsConfigFile, cwd())));
