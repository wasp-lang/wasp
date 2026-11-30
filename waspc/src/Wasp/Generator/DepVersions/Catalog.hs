{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}

-- | The npm dependency versions of the apps that this version of the Generator
-- produces.
--
-- A generated Wasp app depends on npm packages (React, Prisma, Vite, ...), and
-- the Generator writes their version ranges into the app's @package.json@. The
-- Generator owns these versions: the code it generates is written against them.
--
-- So we keep the versions in one list, next to the Generator, and everything
-- that is part (semantically) of the Generator's generated app reads them from
-- it:
--
-- * Generator code, at compile time, with @$$(catalogVersionRange "react")@. A
--   package missing from the list or an invalid range fails the compilation of
--   waspc.
-- * The libs and @packages/spec@, through their @package.json@.
--
-- The list is @catalog.json@, next to this module. Each entry has a version
-- @range@ and, if updating it needs care, a @note@ for whoever updates it. It
-- is JSON so that tools other than waspc can read it without dependencies.
--
-- The monorepo's @.pnpmfile.cjs@ publishes it as the @waspc-generator@ pnpm
-- catalog, so the libs and the spec package depend on
-- @catalog:waspc-generator@, and @pnpm pack@ replaces that with the real range
-- when packing them.
--
-- @mise run check:waspc-generator-catalog@ checks that only those packages use
-- the catalog, that they don't bypass it, and that every entry is read here.
module Wasp.Generator.DepVersions.Catalog
  ( catalogVersionRange,
  )
where

import Data.Aeson (FromJSON)
import qualified Data.Aeson as Aeson
import qualified Data.Map as M
import GHC.Generics (Generic)
import qualified Language.Haskell.TH.Syntax as TH
import qualified Wasp.SemanticVersion as SV

-- | The version range of an npm package in the catalog, read at compile time:
-- @$$(catalogVersionRange "react")@.
catalogVersionRange :: String -> TH.Code TH.Q SV.Range
catalogVersionRange packageName =
  TH.joinCode $ TH.liftTyped <$> readVersionRange packageName

type Catalog = M.Map String CatalogEntry

newtype CatalogEntry
  = CatalogEntry
  { range :: SV.Range
  -- The @note@ of an entry is only for humans, so we don't read it.
  }
  deriving (Generic, FromJSON)

catalogFile :: TH.Q FilePath
catalogFile =
  -- Also listed in @extra-source-files@ in @waspc.cabal@, so that Cabal
  -- rebuilds when it changes.
  TH.makeRelativeToProject "src/Wasp/Generator/DepVersions/catalog.json"

readVersionRange :: String -> TH.Q SV.Range
readVersionRange packageName = do
  catalogPath <- catalogFile
  catalog <- readCatalog
  maybe (failNotFound catalogPath) pure $
    M.lookup packageName catalog
  where
    failNotFound catalogPath =
      fail $ "Package " ++ show packageName ++ " not found in the Generator's dependency catalog (" ++ catalogPath ++ ")"

readCatalog :: TH.Q (M.Map String SV.Range)
readCatalog = do
  catalogPath <- catalogFile
  TH.addDependentFile catalogPath
  catalog :: Catalog <-
    either (failDecoding catalogPath) pure
      =<< TH.runIO (Aeson.eitherDecodeFileStrict catalogPath)
  pure $ range <$> catalog
  where
    failDecoding catalogPath err =
      fail $ "Failed to read " ++ catalogPath ++ ": " ++ err
