module Wasp.Cli.PnpmWorkspaceFile
  ( pnpmWorkspaceFileName,
    removeTopLevelKey,
  )
where

import Data.List (isPrefixOf)

-- This module edits the text of a `pnpm-workspace.yaml`. It handles the shape
-- those files have, top-level keys with indented blocks, not all of YAML.

type YamlText = String

pnpmWorkspaceFileName :: FilePath
pnpmWorkspaceFileName = "pnpm-workspace.yaml"

-- | Drops the top-level key and its block.
removeTopLevelKey :: String -> YamlText -> YamlText
removeTopLevelKey topLevelKey = unlines . removeKey . lines
  where
    removeKey [] = []
    removeKey (line : restOfLines)
      | (topLevelKey ++ ":") `isPrefixOf` line = removeKey $ dropWhile isInBlock restOfLines
      | otherwise = line : removeKey restOfLines

    -- A list's items don't have to be indented.
    isInBlock line = null line || any (`isPrefixOf` line) [" ", "#", "-"]
