module Wasp.Cli.Command.Call where

data Call
  = New Arguments
  | Dev Arguments
  | DeprecatedStart Arguments -- old name of 'Dev'
  | DeprecatedStartDb Arguments -- old name of `wasp db start`
  | Clean
  | Install
  | Uninstall Arguments
  | Compile
  | Db Arguments -- db args
  | Build
  | BuildStart Arguments
  | Version
  | Doctor
  | Telemetry
  | Deps
  | Dockerfile
  | Show Arguments
  | News
  | Studio Arguments
  | PrintBashCompletionInstruction
  | BashCompletionListCommands
  | Deploy Arguments -- deploy cmd passthrough args
  | Help
  | Unknown Arguments -- all args
  deriving (Eq)

type Arguments = [String]
