module Wasp.Cli.Command.Call where

data Call
  = New Arguments
  | Dev Arguments
  | DeprecatedStart Arguments -- old name of 'Dev'
  | Clean Arguments
  | Install Arguments
  | Uninstall Arguments
  | Compile Arguments
  | Db Arguments -- db args
  | Build Arguments
  | BuildStart Arguments
  | Version Arguments
  | Doctor Arguments
  | Telemetry Arguments
  | Deps Arguments
  | Dockerfile Arguments
  | Show Arguments
  | News Arguments
  | Studio Arguments
  | PrintBashCompletionInstruction Arguments
  | BashCompletionListCommands
  | Deploy Arguments -- deploy cmd passthrough args
  | Help
  | Unknown Arguments -- all args
  deriving (Eq)

type Arguments = [String]
