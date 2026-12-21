module Wasp.Generator.WaspLibs
  ( genWaspLibs,
  )
where

import Data.List (nub)
import Wasp.Generator.FileDraft (FileDraft, createCopyLibFileDraft)
import Wasp.Generator.Monad (Generator)
import Wasp.Generator.WaspLibs.WaspLib
  ( WaspLib,
    getTarballPathInGeneratedAppDir,
    getTarballPathInLibsSourceDir,
  )

genWaspLibs :: [WaspLib] -> Generator [FileDraft]
genWaspLibs waspLibs = return $ mkLibCopyDraft <$> nub waspLibs
  where
    mkLibCopyDraft :: WaspLib -> FileDraft
    mkLibCopyDraft waspLib =
      createCopyLibFileDraft
        (getTarballPathInGeneratedAppDir waspLib)
        (getTarballPathInLibsSourceDir waspLib)
