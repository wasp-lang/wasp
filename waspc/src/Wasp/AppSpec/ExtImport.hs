{-# LANGUAGE DeriveAnyClass #-}

module Wasp.AppSpec.ExtImport
  ( ExtImport (..),
    ExtImportName (..),
    ExtImportPath,
    importIdentifier,
    parseExtImportPath,
    showExtImportFromProjectDir,
    showExtImportPathFromProjectDir,
  )
where

import Control.Arrow (left)
import Data.Aeson (FromJSON (parseJSON), object, withObject, (.:), (.:?), (.=))
import Data.Aeson.Types (ToJSON (toJSON))
import Data.Data (Data)
import Data.List (isPrefixOf, stripPrefix)
import Data.Maybe (fromMaybe)
import GHC.Generics (Generic)
import StrongPath (File', Path, Posix, Rel)
import StrongPath qualified as SP
import System.FilePath qualified as FP
import Wasp.Project.Common qualified as Project
import Wasp.Util (isBlank)
import Wasp.Util.TextStyle (styleUserProvidedValue)

data ExtImport = ExtImport
  { -- | What is being imported.
    name :: ExtImportName,
    -- | Path from which we are importing.
    path :: ExtImportPath,
    -- | Local alias used in the Wasp config.
    alias :: Maybe Identifier
  }
  deriving (Show, Eq, Data)

instance ToJSON ExtImport where
  toJSON extImport =
    object
      [ "kind" .= kindStr,
        "name" .= nameStr,
        "path" .= showExtImportPathFromProjectDir extImport.path,
        "alias" .= extImport.alias
      ]
    where
      (kindStr, nameStr) = case extImport.name of
        ExtImportModule n -> ("default" :: String, n)
        ExtImportField n -> ("named", n)

instance FromJSON ExtImport where
  parseJSON = withObject "ExtImport" $ \o -> do
    kindStr <- o .: "kind"
    nameStr <- o .: "name"
    pathStr <- o .: "path"
    aliasStr <- o .:? "alias"
    extImportName <- parseExtImportName kindStr nameStr
    extImportPath <- either fail pure $ parseExtImportPath pathStr
    return $ ExtImport extImportName extImportPath aliasStr
    where
      parseExtImportName kindStr nameStr = case kindStr of
        "default" -> pure $ ExtImportModule nameStr
        "named" -> pure $ ExtImportField nameStr
        _
          | isBlank kindStr -> fail "Failed to parse import kind: it is empty."
          | otherwise -> fail $ "Failed to parse import kind: " <> styleUserProvidedValue kindStr

type ExtImportPath = Path Posix (Rel Project.UserSrcDir) File'

type Identifier = String

data ExtImportName
  = -- | Represents external imports like @import Identifier from "file.js"@
    ExtImportModule Identifier
  | -- | Represents external imports like @import { Identifier } from "file.js"@
    ExtImportField Identifier
  deriving (Show, Eq, Data, Generic, FromJSON, ToJSON)

importIdentifier :: ExtImport -> Identifier
importIdentifier (ExtImport importName _ maybeAlias) = case maybeAlias of
  Just aliasName -> aliasName
  Nothing -> case importName of
    ExtImportModule n -> n
    ExtImportField n -> n

parseExtImportPath :: String -> Either String ExtImportPath
parseExtImportPath extImportPath = case stripImportPrefix extImportPath of
  Nothing -> Left $ "Path in external import must start with " ++ styleUserProvidedValue extSrcPrefix ++ "!"
  Just relFileFP ->
    left
      (("Failed to parse relative posix path to file: " ++) . show)
      $ SP.parseRelFileP relFileFP
  where
    stripImportPrefix = stripPrefix extSrcPrefix

showExtImportFromProjectDir :: ExtImport -> String
showExtImportFromProjectDir extImport = importClause ++ " from \"" ++ showExtImportPathFromProjectDir extImport.path ++ "\""
  where
    importClause = case extImport.name of
      ExtImportModule n -> withAlias n
      ExtImportField n -> "{ " ++ withAlias n ++ " }"
    withAlias n = case extImport.alias of
      Just a | a /= n -> n ++ " as " ++ a
      _ -> n

showExtImportPathFromProjectDir :: ExtImportPath -> String
showExtImportPathFromProjectDir extImportPath
  | [".."] `isPrefixOf` FP.splitPath relPathStr = relPathStr
  | otherwise = FP.joinPath [".", relPathStr]
  where
    relPathStr = SP.fromRelFileP $ srcDirP SP.</> extImportPath

    srcDirP =
      fromMaybe
        (error "Internal error. Failed to convert srcDirInWaspProjectDir to POSIX. This should never happen.")
        (SP.relDirToPosix Project.srcDirInWaspProjectDir)

extSrcPrefix :: String
extSrcPrefix = "@src/"
