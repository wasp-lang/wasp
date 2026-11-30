-- | The npm dependency versions of the apps that this version of the Generator
-- produces.
--
-- A generated Wasp app depends on npm packages (React, Prisma, Vite, ...), and
-- the Generator writes their version ranges into the app's @package.json@. The
-- Generator owns these versions: the code it generates is written against
-- them.
--
-- Part of that generated code is prebuilt: the Wasp libs (@packages/libs/*@)
-- are built and packed ahead of time, embedded into waspc's data dir, and added
-- to the generated app as dependencies. They have no other consumer, so they
-- are Generator output too, and they build against these same versions.
-- @packages/spec@ (\@wasp/spec) is installed into the Wasp project next to
-- those dependencies, so its versions must fall in line as well.
--
-- So we keep the versions in one list, next to the Generator, and everything
-- that is part of the Generator's output reads them from it:
--
-- * Generator code, at compile time, with @[catalogVersionRange|react|]@. The
--   package name is a literal, and a package missing from the list or an
--   invalid range fails the compilation of waspc.
-- * The libs and @packages/spec@, through their @package.json@.
--
-- Nothing else in the monorepo should depend on these versions. If some other
-- code happens to use the same package, it declares its own version.
--
-- Implementation:
--
-- The list is @catalog.json@, next to this module. Each entry has a version
-- @range@ and, if updating it needs care, a @note@ for whoever updates it. It is
-- JSON so that tools other than waspc can read it without dependencies. The monorepo's @.pnpmfile.cjs@
-- publishes it as the @generator@ pnpm catalog, so the libs and the spec
-- package depend on @catalog:generator@, and @pnpm pack@ replaces that with the
-- real range when packing them. @mise run check:generator-catalog@ checks that
-- only those packages use the catalog, that they don't bypass it, and that
-- every entry is read here.
module Wasp.Generator.DepVersions.Catalog
  ( catalogVersionRange,
  )
where

import Data.Aeson ((.:))
import qualified Data.Aeson as Aeson
import qualified Data.Map as M
import qualified Language.Haskell.TH.Quote as TH
import qualified Language.Haskell.TH.Syntax as TH
import qualified Wasp.SemanticVersion as SV

-- | The version range of an npm package in the catalog, e.g.
-- @[catalogVersionRange|react|]@.
--
-- It is a quasi-quoter, and not a function, on purpose. A quasi-quoter always
-- runs at compile time, so a missing package or an invalid range fails the
-- build instead of a running Wasp. And its argument is always a literal
-- string, so we (and tooling) can see which packages the Generator reads just
-- by looking at the source.
catalogVersionRange :: TH.QuasiQuoter
catalogVersionRange =
  TH.QuasiQuoter
    { TH.quoteExp = quoteVersionRange,
      TH.quotePat = notAnExpression "pattern",
      TH.quoteType = notAnExpression "type",
      TH.quoteDec = notAnExpression "declaration"
    }
  where
    notAnExpression what _ = fail $ "catalogVersionRange can't be used as a " ++ what ++ ", only as an expression"

quoteVersionRange :: String -> TH.Q TH.Exp
quoteVersionRange packageName = do
  versionRange <- readVersionRange packageName
  TH.lift versionRange

readVersionRange :: String -> TH.Q SV.Range
readVersionRange packageName = do
  catalog <- readCatalog
  versionRange <-
    maybe
      (fail $ "Package " ++ show packageName ++ " not found in the Generator's dependency catalog (" ++ catalogPath ++ ")")
      pure
      (M.lookup packageName catalog)
  either
    (\err -> fail $ "Invalid version range for " ++ show packageName ++ " in the Generator's dependency catalog (" ++ catalogPath ++ "): " ++ show err)
    pure
    (SV.parseRange versionRange)

-- | Also listed in @extra-source-files@ in @waspc.cabal@, so that Cabal
-- rebuilds when it changes.
catalogPath :: FilePath
catalogPath = "src/Wasp/Generator/DepVersions/catalog.json"

readCatalog :: TH.Q (M.Map String String)
readCatalog = do
  catalogFile <- TH.makeRelativeToProject catalogPath
  TH.addDependentFile catalogFile
  catalog <-
    TH.runIO (Aeson.eitherDecodeFileStrict catalogFile)
      >>= either (\err -> fail $ "Failed to read " ++ catalogPath ++ ": " ++ err) pure
  pure $ entryRange <$> catalog

-- | The @note@ of an entry is only for humans, so we don't read it.
newtype CatalogEntry = CatalogEntry {entryRange :: String}

instance Aeson.FromJSON CatalogEntry where
  parseJSON = Aeson.withObject "CatalogEntry" $ \entry ->
    CatalogEntry <$> entry .: "range"
