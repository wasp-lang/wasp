module Wasp.Problem
  ( Problem (..),
    problem,
  )
where

-- | An error or a warning for the user.
newtype Problem = Problem
  { description :: String
  }
  deriving (Eq, Show)

problem :: String -> Problem
problem problemDescription = Problem {description = problemDescription}
