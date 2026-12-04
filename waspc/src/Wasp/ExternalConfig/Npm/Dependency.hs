module Wasp.ExternalConfig.Npm.Dependency
  ( Dependency (..),
    make,
  )
where

data Dependency = Dependency
  { name :: !String,
    -- | NOTE: By npm docs, this can be semver version range,
    -- but it can also be a URL (tarball, git or Github), or a local file path.
    version :: !String
  }
  deriving (Show, Eq)

make :: (String, String) -> Dependency
make (n, v) = Dependency {name = n, version = v}
