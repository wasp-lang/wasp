import cliPackageJson from "#/package.json" with { type: "json" };
import * as fs from "node:fs";
import * as path from "node:path";
import { fileURLToPath } from "node:url";

export const TEMPLATES_DIR = path.resolve(import.meta.dirname, "../templates");

export const CLI_PACKAGE_SOURCE_DIR = path.dirname(
  fileURLToPath(import.meta.resolve("#/package.json")),
);
export const CLI_PACKAGE_NAME = cliPackageJson.name;
export const CLI_PACKAGE_STATIC_FILES = ["dist", "readme.md"];

export function copyStaticFiles(
  fileNames: string[],
  sourceDir: string,
  destDir: string,
) {
  console.group("Copying static files...");

  for (const fileName of fileNames) {
    fs.cpSync(path.join(sourceDir, fileName), path.join(destDir, fileName), {
      recursive: true,
    });
    console.log(`Copied ${fileName}`);
  }

  console.groupEnd();
}
