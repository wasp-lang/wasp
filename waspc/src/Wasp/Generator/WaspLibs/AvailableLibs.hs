module Wasp.Generator.WaspLibs.AvailableLibs
  ( authLib,
    clientLib,
    devtoolsLib,
    mcpLib,
    sdkCoreLib,
    serverLib,
    testUtilsLib,
    viteSsrLib,
  )
where

import StrongPath (reldir)
import Wasp.Generator.WaspLibs.WaspLib (WaspLib, makeWaspLib)

authLib :: WaspLib
authLib = makeWaspLib "@wasp/lib-auth" [reldir|auth|]

clientLib :: WaspLib
clientLib = makeWaspLib "@wasp/lib-client" [reldir|client|]

devtoolsLib :: WaspLib
devtoolsLib = makeWaspLib "@wasp/lib-devtools" [reldir|devtools|]

mcpLib :: WaspLib
mcpLib = makeWaspLib "@wasp/lib-mcp" [reldir|mcp|]

sdkCoreLib :: WaspLib
sdkCoreLib = makeWaspLib "@wasp/lib-sdk-core" [reldir|sdk-core|]

serverLib :: WaspLib
serverLib = makeWaspLib "@wasp/lib-server" [reldir|server|]

testUtilsLib :: WaspLib
testUtilsLib = makeWaspLib "@wasp/lib-test-utils" [reldir|test-utils|]

viteSsrLib :: WaspLib
viteSsrLib = makeWaspLib "@wasp/lib-vite-ssr" [reldir|vite-ssr|]
