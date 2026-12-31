module Wasp.Problem
  ( Problem (..),
    ToolOutput (..),
    problem,
    problemWithToolOutput,
    describeProblem,
  )
where

import Data.List (isSuffixOf)
import Wasp.Util (trim)

-- | An error or a warning for the user.
data Problem = Problem
  { headline :: String,
    -- | More about it, or how to fix it. Can be empty.
    details :: String,
    -- | What the tool that ran into the problem printed, if it was a tool
    -- that ran into it.
    toolOutput :: Maybe ToolOutput
  }
  deriving (Eq, Show)

-- | What a tool that Wasp ran printed before it failed.
data ToolOutput = ToolOutput
  { -- | The tool as the user knows it (e.g. "npm install"), not the exact
    -- command line.
    command :: String,
    exitCode :: Int,
    output :: String
  }
  deriving (Eq, Show)

-- | The compiler describes an error or a warning with a single text, whose
-- first line says what it is about.
problem :: String -> Problem
problem text = Problem {headline = firstLine, details = dropWhile (== '\n') otherLines, toolOutput = Nothing}
  where
    (firstLine, otherLines) = break (== '\n') $ trim text

problemWithToolOutput :: String -> ToolOutput -> Problem
problemWithToolOutput text failedToolOutput = (problem text) {toolOutput = Just failedToolOutput}

describeProblem :: Problem -> String
describeProblem Problem {headline = problemHeadline, details = ""} = problemHeadline
describeProblem Problem {headline = problemHeadline, details = problemDetails}
  -- A headline that is a full sentence is followed by the details as they are.
  | "." `isSuffixOf` problemHeadline = problemHeadline ++ " " ++ problemDetails
  | otherwise = problemHeadline ++ ": " ++ problemDetails
