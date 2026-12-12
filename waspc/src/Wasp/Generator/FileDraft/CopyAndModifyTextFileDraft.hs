module Wasp.Generator.FileDraft.CopyAndModifyTextFileDraft
  ( CopyAndModifyTextFileDraft (..),
  )
where

import Control.Monad (when)
import qualified Data.Text as T
import qualified Data.Text.IO as T.IO
import StrongPath (Abs, File', Path', Rel, (</>))
import qualified StrongPath as SP
import System.IO.Error (doesNotExistErrorType, mkIOError)
import Wasp.Generator.Common (GeneratedAppDir)
import Wasp.Generator.FileDraft.Writable
import Wasp.Generator.FileDraft.WritableMonad
import Wasp.Util (checksumFromText)

-- | File draft based on existing text file + some modifications.
data CopyAndModifyTextFileDraft = CopyAndModifyTextFileDraft
  { -- | Path where the file will be copied to.
    dstPath :: !(Path' (Rel GeneratedAppDir) File'),
    -- | Absolute path of source file to copy.
    srcPath :: !(Path' Abs File'),
    failIfSrcDoesNotExist :: !Bool,
    modify :: !(T.Text -> T.Text)
  }

instance Writable CopyAndModifyTextFileDraft where
  write absDstDirPath draft = do
    srcFileExists <- doesFileExist (SP.fromAbsFile draft.srcPath)
    if srcFileExists
      then do
        createDirectoryIfMissing True (SP.fromAbsDir $ SP.parent absDraftDstPath)
        readFileAsText (SP.fromAbsFile draft.srcPath)
          >>= writeFileFromText (SP.fromAbsFile absDraftDstPath) . draft.modify
      else
        when
          draft.failIfSrcDoesNotExist
          ( throwIO $
              mkIOError
                doesNotExistErrorType
                "Source file of CopyTextFileDraft does not exist."
                Nothing
                (Just $ SP.fromAbsFile draft.srcPath)
          )
    where
      absDraftDstPath = absDstDirPath </> draft.dstPath

  -- NOTE: We are reading file here, but then also again later in the "write", so
  --   we are reading file at least twice! Any way to avoid it?
  --   Idea: We could cache it in an mvar in the CopyTextFileDraft.
  getChecksum draft =
    checksumFromText . draft.modify <$> T.IO.readFile (SP.fromAbsFile draft.srcPath)

  getDstPath draft = Left draft.dstPath
