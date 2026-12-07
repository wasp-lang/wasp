module Wasp.Problem
  ( Problem (..),
    problem,
    describeProblem,
  )
where

import Wasp.Util (trim)

-- | An error or a warning for the user.
data Problem = Problem
  { headline :: String,
    -- | More about it, or how to fix it. Can be empty.
    details :: String
  }
  deriving (Eq, Show)

-- | The compiler describes an error or a warning with a single text, whose
-- first line says what it is about.
problem :: String -> Problem
problem text = Problem {headline = firstLine, details = dropWhile (== '\n') otherLines}
  where
    (firstLine, otherLines) = break (== '\n') $ trim text

describeProblem :: Problem -> String
describeProblem Problem {headline = problemHeadline, details = ""} = problemHeadline
describeProblem Problem {headline = problemHeadline, details = problemDetails} = problemHeadline ++ ": " ++ problemDetails
