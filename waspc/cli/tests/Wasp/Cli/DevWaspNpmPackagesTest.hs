module Wasp.Cli.DevWaspNpmPackagesTest where

import Test.Hspec
import Wasp.Cli.DevWaspNpmPackages (doesLockfileHaveOldTarball)

spec_doesLockfileHaveOldTarball :: Spec
spec_doesLockfileHaveOldTarball = do
  it "is false when the lockfile has the checksum of the tarball" $ do
    doesLockfileHaveOldTarball (lockfileWithChecksum checksumOfAbc) "wasp.tgz" "abc" `shouldBe` False

  it "is true when the lockfile has another checksum" $ do
    doesLockfileHaveOldTarball (lockfileWithChecksum checksumOfAbc) "wasp.tgz" "abcd" `shouldBe` True

  it "is false when the lockfile doesn't name the tarball" $ do
    doesLockfileHaveOldTarball (lockfileWithChecksum checksumOfAbc) "other.tgz" "abcd" `shouldBe` False

  it "is false when the lockfile only names the tarball as an optional peer dependency" $ do
    doesLockfileHaveOldTarball "peerDependencies: file:./wasp.tgz" "wasp.tgz" "abc" `shouldBe` False
  where
    lockfileWithChecksum checksum =
      "dependencies: file:./wasp.tgz\nresolved: file:wasp.tgz, integrity: sha512-" <> checksum

    checksumOfAbc = "3a81oZNherrMQXNJriBBMRLm+k6JqX6iCp7u5ktV05ohkpkqJ0/BqDa6PCOj/uu9RU1EI2Q86A4qmslPpUyknw=="
