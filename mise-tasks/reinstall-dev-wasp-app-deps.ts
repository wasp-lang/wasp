#!/usr/bin/env node
//MISE description="Copies the dev Wasp npm packages into the current Wasp app and reinstalls its npm dependencies against them, after dropping their stale lockfile entries. Run it from a Wasp app directory."
//MISE dir="{{cwd}}"

import { reinstallDevWaspAppDeps } from "../waspc/tools/reinstallDevWaspAppDeps.ts";

await reinstallDevWaspAppDeps(process.cwd());
