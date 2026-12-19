// The server and the db seeds preload this file (`node -r`) and run from the
// Wasp project dir. Requiring `dotenv` from here resolves it from the
// generated app, which has it in its `node_modules` under every package
// manager.
require("dotenv").config({ path: require("node:path").join(__dirname, ".env") });
