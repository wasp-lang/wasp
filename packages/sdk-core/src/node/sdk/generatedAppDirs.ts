import * as path from "node:path";

// Keep in sync with `generatedAppDirInWaspProjectDir` in `Wasp.Project.Common`.
const generatedAppDirInProjectDir = ".wasp/out";
// Keep in sync with `sdkRootDirInGeneratedAppDir` in
// `Wasp.Generator.SdkGenerator.Common`.
const sdkDirInGeneratedAppDir = "sdk/wasp";

export function getGeneratedAppDir(projectDir: string): string {
  return path.resolve(projectDir, generatedAppDirInProjectDir);
}

export function getSdkDir(generatedAppDir: string): string {
  return path.join(generatedAppDir, sdkDirInGeneratedAppDir);
}
