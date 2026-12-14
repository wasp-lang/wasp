module Wasp.Generator.FileDraft.TextFileDraft
  ( TextFileDraft (..),
  )
where

import Data.Text (Text)
import StrongPath (File', Path', Rel, (</>))
import qualified StrongPath as SP
import Wasp.Generator.Common (GeneratedAppDir)
import Wasp.Generator.FileDraft.Writable
import Wasp.Generator.FileDraft.WritableMonad
import Wasp.Util (checksumFromText)

-- | File draft based on text, that is to be written to file when time comes.
data TextFileDraft = TextFileDraft
  { -- | Path where file will be generated.
    dstPath :: !(Path' (Rel GeneratedAppDir) File'),
    content :: Text
  }
  deriving (Show, Eq)

instance Writable TextFileDraft where
  write dstDir draft = do
    createDirectoryIfMissing True (SP.fromAbsDir $ SP.parent absDraftDstPath)
    writeFileFromText (SP.fromAbsFile absDraftDstPath) draft.content
    where
      absDraftDstPath = dstDir </> draft.dstPath

  getChecksum = return . checksumFromText . content

  getDstPath draft = Left draft.dstPath
