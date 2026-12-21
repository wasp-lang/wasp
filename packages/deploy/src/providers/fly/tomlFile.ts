import fs from "fs";
import path from "node:path";
import toml from "toml";
import { TwoServicesLayoutError } from "../../common/singleService.js";
import {
  assertDirExists,
  assertDirPathIsAbsolute,
} from "../../common/validation.js";
import { CommonCmdOptions } from "./CommonCmdOptions.js";

// The name differs from the ones in the two services layout, so we can tell
// which layout an app has. It's also not `fly.toml`, so running `flyctl deploy`
// in the project doesn't deploy the wrong directory.
const tomlFileName = "fly-app.toml";

const twoServicesTomlFileNames = ["fly-server.toml", "fly-client.toml"];

type TomlDirOptions = Pick<CommonCmdOptions, "flyTomlDir" | "waspProjectDir">;

export function getTomlFilePath({
  flyTomlDir,
  waspProjectDir,
}: TomlDirOptions): string {
  return path.join(flyTomlDir || waspProjectDir, tomlFileName);
}

export function assertNoTwoServicesTomlFiles({
  flyTomlDir,
  waspProjectDir,
}: TomlDirOptions): void {
  const dirs = flyTomlDir ? [flyTomlDir, waspProjectDir] : [waspProjectDir];
  const twoServicesTomlFile = dirs
    .flatMap((dir) => twoServicesTomlFileNames.map((f) => path.join(dir, f)))
    .find((tomlFile) => fs.existsSync(tomlFile));

  if (twoServicesTomlFile !== undefined) {
    throw new TwoServicesLayoutError(`Found ${twoServicesTomlFile}.`);
  }
}

export function tomlExistsInProject(tomlFilePath: string): boolean {
  return fs.existsSync(tomlFilePath);
}

export function copyLocalTomlToProject(tomlFilePath: string): void {
  fs.copyFileSync("fly.toml", tomlFilePath);
}

export function copyProjectTomlLocally(tomlFilePath: string): void {
  fs.copyFileSync(tomlFilePath, "fly.toml");
}

export function localTomlExists(): boolean {
  return fs.existsSync("fly.toml");
}

export function deleteLocalToml(): void {
  if (localTomlExists()) {
    fs.unlinkSync("fly.toml");
  }
}

export function getAppNameFromToml(path: string): string {
  const content = fs.readFileSync(path, "utf8");
  const data = toml.parse(content);
  return data.app;
}

export function getInferredBasenameFromToml(tomlFilePath: string): string {
  return inferBasename(getAppNameFromToml(tomlFilePath));
}

export function inferBasename(flyAppName: string): string {
  return flyAppName.replace(/-server$/, "");
}

export function replaceLineInLocalToml(
  searchValue: string | RegExp,
  replaceValue: string,
): void {
  const content = fs.readFileSync("fly.toml", "utf8");
  const updatedContent = content.replace(searchValue, replaceValue);
  fs.writeFileSync("fly.toml", updatedContent);
}

export function addTopLevelLineToLocalToml(line: string): void {
  const content = fs.readFileSync("fly.toml", "utf8");
  fs.writeFileSync("fly.toml", addTopLevelLineToToml(content, line));
}

// Everything after a table's header belongs to the table, so top-level options
// have to come before the first one.
export function addTopLevelLineToToml(content: string, line: string): string {
  const firstTableIndex = content.search(/^\s*\[/m);
  if (firstTableIndex === -1) {
    return `${content.trimEnd()}\n${line}\n`;
  }
  const beforeTables = content.slice(0, firstTableIndex).trimEnd();
  const tables = content.slice(firstTableIndex).trimStart();
  return `${beforeTables}\n${line}\n\n${tables}`;
}

export function doesLocalTomlContainLine(
  searchValue: string | RegExp,
): boolean {
  const content = fs.readFileSync("fly.toml", "utf8");
  return content.search(searchValue) !== -1;
}

export function assertFlyTomlDirIsAbsoluteAndPresent(
  flyTomlDirPath: string,
): void {
  const dirNameInError = "TOML directory";
  assertDirPathIsAbsolute(flyTomlDirPath, dirNameInError);
  assertDirExists(flyTomlDirPath, dirNameInError);
}
