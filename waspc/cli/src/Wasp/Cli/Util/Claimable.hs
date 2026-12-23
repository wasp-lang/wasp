module Wasp.Cli.Util.Claimable
  ( Claimable (..),
    claim,
    latest,
  )
where

-- | A value that always keeps its latest state, while allowing a single
-- consumer to claim each new value once via 'claim'.
data Claimable a
  = Unclaimed a
  | Claimed a
  deriving (Show, Eq, Functor)

claim :: Claimable a -> (Claimable a, Maybe a)
claim (Unclaimed x) = (Claimed x, Just x)
claim (Claimed x) = (Claimed x, Nothing)

latest :: Claimable a -> a
latest (Unclaimed x) = x
latest (Claimed x) = x
