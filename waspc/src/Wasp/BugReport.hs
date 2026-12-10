module Wasp.BugReport
  ( bugReportRequest,
    newIssueUrl,
  )
where

bugReportRequest :: String
bugReportRequest = "This is most likely a bug in Wasp. Please report it at " ++ newIssueUrl ++ "."

newIssueUrl :: String
newIssueUrl = "https://github.com/wasp-lang/wasp/issues/new"
