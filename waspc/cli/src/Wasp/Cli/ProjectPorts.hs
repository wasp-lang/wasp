module Wasp.Cli.ProjectPorts
  ( findProjectPort,
  )
where

import Network.Socket (PortNumber)
import Wasp.Cli.Command (Command)
import Wasp.Cli.Port (resolvePort)
import Wasp.Cli.ProjectRunConfig (defaultDevPort)

findProjectPort :: Maybe PortNumber -> Command PortNumber
findProjectPort requestedPort =
  resolvePort
    requestedPort
    defaultDevPort
    []
    "Choose a different port with --client-port, or free up this one."
    "Free up some ports, or choose one yourself with --client-port."
