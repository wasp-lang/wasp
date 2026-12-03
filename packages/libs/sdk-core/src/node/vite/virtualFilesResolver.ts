import * as path from "node:path";

export type VirtualFiles = {
  ids: ReadonlyMap<string, string>;
  files: ReadonlyMap<string, VirtualFileDefinition>;
};

export type VirtualFileDefinition = {
  /** Module ID that the virtual module is imported by. */
  id: string;
  /** Path of the file on disk that the virtual module's content comes from. */
  path: string;
  getContent: () => Promise<string>;
};

export const makeVirtualFilesResolver =
  (files: VirtualFileDefinition[]) =>
  (rootPath: string): VirtualFiles => {
    const filesWithAbsPath = files.map((d) => ({
      ...d,
      absPath: path.resolve(rootPath, path.basename(d.id)),
    }));

    const ids = new Map(
      filesWithAbsPath.flatMap((d) =>
        // We'll resolve both the relative and absolute paths for the virtual
        // files, since Vite and other plugins may request either.
        [
          [d.id, d.absPath],
          [d.absPath, d.absPath],
        ],
      ),
    );

    const filesById = new Map(filesWithAbsPath.map((d) => [d.absPath, d]));

    return { ids, files: filesById };
  };
