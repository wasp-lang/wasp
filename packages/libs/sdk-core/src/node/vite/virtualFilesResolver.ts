import * as path from "node:path";

/** ID that a virtual file is imported by (e.g. `/@wasp/routes.tsx`). */
type Id = string;

/**
 * ID that a virtual file's imports resolve to: an absolute path in the Vite
 * root, named after the basename of the file's {@link Id}. No file exists at
 * that path.
 */
type ResolvedId = string;

/** Path of the file on disk that a virtual file's content comes from. */
type SourcePath = string;

export type VirtualFiles = {
  /**
   * Maps every ID a virtual file can be requested by, its {@link Id} or its
   * {@link ResolvedId}, to its {@link ResolvedId}.
   */
  ids: ReadonlyMap<Id | ResolvedId, ResolvedId>;
  files: ReadonlyMap<ResolvedId, VirtualFileDefinition>;
};

export type VirtualFileDefinition = {
  id: Id;
  path: SourcePath;
  getContent: () => Promise<string>;
};

export const makeVirtualFilesResolver =
  (files: VirtualFileDefinition[]) =>
  (rootPath: string): VirtualFiles => {
    const filesWithResolvedId = files.map((d) => ({
      ...d,
      resolvedId: path.resolve(rootPath, path.basename(d.id)),
    }));

    const ids = new Map(
      filesWithResolvedId.flatMap((d) =>
        // We'll resolve both the original and resolved IDs for the virtual
        // files, since Vite and other plugins may request either.
        [
          [d.id, d.resolvedId],
          [d.resolvedId, d.resolvedId],
        ],
      ),
    );

    const filesByResolvedId = new Map(
      filesWithResolvedId.map((d) => [d.resolvedId, d]),
    );

    return { ids, files: filesByResolvedId };
  };
