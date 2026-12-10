module Wasp.BugReport
  ( bugReportRequest,
    newIssueUrl,
  )
where

import Wasp.Util.TextStyle (styleLiteral)

bugReportRequest :: String
bugReportRequest = "This is most likely a bug in Wasp. Please report it at " ++ styleLiteral newIssueUrl ++ "."

newIssueUrl :: String
newIssueUrl = "https://github.com/wasp-lang/wasp/issues/new"
