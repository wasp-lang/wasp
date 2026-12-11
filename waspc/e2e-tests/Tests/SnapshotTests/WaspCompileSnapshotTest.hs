module Tests.SnapshotTests.WaspCompileSnapshotTest (waspCompileSnapshotTest) where

import ShellCommands
  ( createSnapshotWaspProjectFromMinimalStarter,
    inSnapshotWaspProjectDir,
    waspCliCompile,
  )
import SnapshotTest (SnapshotTest, makeSnapshotTestWithPackageManagerFiles)

waspCompileSnapshotTest :: SnapshotTest
waspCompileSnapshotTest =
  makeSnapshotTestWithPackageManagerFiles
    "wasp-compile"
    [ createSnapshotWaspProjectFromMinimalStarter,
      inSnapshotWaspProjectDir
        [waspCliCompile]
    ]
