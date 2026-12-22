import fs from "fs";
import path from "node:path";
import toml from "toml";
import {
  assertDirExists,
  assertDirPathIsAbsolute,
} from "../../common/validation.js";
import { CommonCmdOptions } from "./CommonCmdOptions.js";

// It's not `fly.toml`, so running `flyctl deploy` in the project doesn't deploy
// the wrong directory.
const tomlFileName = "fly-app.toml";

type TomlDirOptions = Pick<CommonCmdOptions, "flyTomlDir" | "waspProjectDir">;

export function getTomlFilePath({
  flyTomlDir,
  waspProjectDir,
}: TomlDirOptions): string {
  return path.join(flyTomlDir || waspProjectDir, tomlFileName);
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

// Fly doesn't show the values of secrets, so the address that `wasp deploy`
// builds into the app's prerendered pages can't come from the app. Apps with
// their own domain set it in the toml file instead.
export function getAppUrlBuildArgFromToml(
  path: string,
  appUrlBuildArgName: string,
): string | undefined {
  const content = fs.readFileSync(path, "utf8");
  const data = toml.parse(content);
  const value = data.build?.args?.[appUrlBuildArgName];
  return typeof value === "string" ? value : undefined;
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
