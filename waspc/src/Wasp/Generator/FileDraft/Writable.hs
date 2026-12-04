module Wasp.Generator.FileDraft.Writable
  ( Writable (..),
    Checksum,
    FileOrDirPathRelativeTo,
  )
where

import StrongPath (Abs, Dir, Dir', File', Path', Rel)
import Wasp.Generator.Common (GeneratedAppDir)
import Wasp.Generator.FileDraft.WritableMonad
import Wasp.Util (Checksum)

type FileOrDirPathRelativeTo a = Either (Path' (Rel a) File') (Path' (Rel a) Dir')

class Writable w where
  -- | Write file somewhere in the provided generated app directory.
  write ::
    (WritableMonad m) =>
    Path' Abs (Dir GeneratedAppDir) ->
    w ->
    m ()

  getChecksum :: w -> IO Checksum

  getDstPath :: w -> FileOrDirPathRelativeTo GeneratedAppDir
