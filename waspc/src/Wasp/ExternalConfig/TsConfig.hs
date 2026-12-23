{-# LANGUAGE DeriveAnyClass #-}

module Wasp.ExternalConfig.TsConfig
  ( TsConfig (..),
    CompilerOptions (..),
    TsConfigReference (..),
    TsConfigFile,
  )
where

import Data.Aeson
  ( FromJSON,
    genericParseJSON,
    parseJSON,
  )
import Data.Aeson qualified as Aeson
import Data.Map.Strict (Map)
import GHC.Generics (Generic)

-- | A tsconfig with everything it extends applied.
data TsConfig = TsConfig
  { compilerOptions :: !(Maybe CompilerOptions),
    include :: !(Maybe [String]),
    exclude :: !(Maybe [String]),
    files :: !(Maybe [String]),
    references :: !(Maybe [TsConfigReference])
  }
  deriving (Show, Generic, FromJSON)

data CompilerOptions = CompilerOptions
  { _module :: !(Maybe String),
    target :: !(Maybe String),
    composite :: !(Maybe Bool),
    skipLibCheck :: !(Maybe Bool),
    moduleResolution :: !(Maybe String),
    moduleDetection :: !(Maybe String),
    isolatedModules :: !(Maybe Bool),
    jsx :: !(Maybe String),
    strict :: !(Maybe Bool),
    esModuleInterop :: !(Maybe Bool),
    lib :: !(Maybe [String]),
    types :: !(Maybe [String]),
    paths :: !(Maybe (Map String [String])),
    allowJs :: !(Maybe Bool),
    outDir :: !(Maybe String),
    noEmit :: !(Maybe Bool),
    noCheck :: !(Maybe Bool)
  }
  deriving (Show, Generic)

instance FromJSON CompilerOptions where
  parseJSON =
    genericParseJSON $
      Aeson.defaultOptions {Aeson.fieldLabelModifier = modifyFieldLabel}
    where
      -- "module" is a reserved keyword in Haskell, so we use "_module" instead.
      modifyFieldLabel "_module" = "module"
      modifyFieldLabel other = other

newtype TsConfigReference = TsConfigReference
  { path :: String
  }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (FromJSON)

class TsConfigFile f
