module Wasp.Generator.WaspLibs.AvailableLibs
  ( authLib,
    sdkCoreLib,
    testUtilsLib,
    viteSsrLib,
  )
where

import StrongPath (reldir)
import Wasp.Generator.WaspLibs.WaspLib (WaspLib, makeWaspLib)

authLib :: WaspLib
authLib = makeWaspLib "@wasp/lib-auth" [reldir|auth|]

sdkCoreLib :: WaspLib
sdkCoreLib = makeWaspLib "@wasp/lib-sdk-core" [reldir|sdk-core|]

testUtilsLib :: WaspLib
testUtilsLib = makeWaspLib "@wasp/lib-test-utils" [reldir|test-utils|]

viteSsrLib :: WaspLib
viteSsrLib = makeWaspLib "@wasp/lib-vite-ssr" [reldir|vite-ssr|]
