module Wasp.Generator.WaspLibs.AvailableLibs
  ( waspLibs,
    authLib,
    clientLib,
    sdkCoreLib,
    testUtilsLib,
    viteSsrLib,
  )
where

import StrongPath (reldir)
import Wasp.Generator.WaspLibs.WaspLib qualified as WaspLib

-- | Every lib. All of them get copied into the generated app, and each
-- generated package depends on the ones it uses.
waspLibs :: [WaspLib.WaspLib]
waspLibs =
  [ authLib,
    clientLib,
    sdkCoreLib,
    testUtilsLib,
    viteSsrLib
  ]

-- NOTE: The package names of the libs should match the names in the
-- `package.json` files of the libs in the <repo>/packages/libs directory.

authLib :: WaspLib.WaspLib
authLib = WaspLib.makeWaspLib "@wasp/lib-auth" [reldir|auth|]

clientLib :: WaspLib.WaspLib
clientLib = WaspLib.makeWaspLib "@wasp/lib-client" [reldir|client|]

sdkCoreLib :: WaspLib.WaspLib
sdkCoreLib = WaspLib.makeWaspLib "@wasp/lib-sdk-core" [reldir|sdk-core|]

testUtilsLib :: WaspLib.WaspLib
testUtilsLib = WaspLib.makeWaspLib "@wasp/lib-test-utils" [reldir|test-utils|]

viteSsrLib :: WaspLib.WaspLib
viteSsrLib = WaspLib.makeWaspLib "@wasp/lib-vite-ssr" [reldir|vite-ssr|]
