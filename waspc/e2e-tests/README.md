# End-to-End tests for `waspc`

The purpose of e2e tests is to **verify that the Wasp binary works as expected**.
We are not concerned with the internal implementation, only its interface and outputs.

## More on purpose

**Interface** is exposed through the Wasp CLI.
We want to test the behavior of all of the Wasp CLI commands.
Every command is treated as a black box.

The main **outputs** of `waspc` are Wasp applications.
We want to validate that CLI commands correctly generate or modify Wasp applications.
In addition to applications, we also cover secondary outputs, such as the installation and uninstallation of the CLI itself, `bash` completions, and more.

## Package managers

The tests create and run the test apps with a package manager.

The snapshot tests always run with the same ones, see ["Snapshots and package managers"](#snapshots-and-package-managers).

The other tests run with pnpm by default.
`WASP_E2E_TEST_PACKAGE_MANAGERS` chooses others: a comma-separated list of the package managers Wasp supports (`npm`, `pnpm`, `bun`), or `all`.

```sh
WASP_E2E_TEST_PACKAGE_MANAGERS=pnpm,npm mise run test:waspc:e2e
WASP_E2E_TEST_PACKAGE_MANAGERS=all mise run test:waspc:e2e
```

Those tests run once with each chosen package manager, one package manager after another.
The CI runs them with pnpm on pull requests, and with all of them on `main` and on releases.

The package manager is part of the context the shell commands are built in (`WaspProjectContext` in `waspc/e2e-tests/ShellCommands.hs`), so a command that goes through a package manager reads it from there.

## Test variants

`waspc e2e-tests` consist of two different tests variants:

1. **Tests**: tests whose output we don't need to save
2. **Snapshot Tests**: tests whose output we want to save

### Tests

We test Wasp CLI commands whose outputs we can discard.

Tests execute their test cases in the `TestCaseDir`s.
The `TestCaseDir`s are created in the `waspc/e2e-tests/test-outputs/` directory.
A `TestCaseDir` is removed when its test case passes and kept when it fails, so you can inspect what went wrong.
To keep the `TestCaseDir`s of passed test cases too, set `WASP_E2E_TESTS_KEEP_OUTPUTS=1`.
While the exact files within a `TestCaseDir` aren't strictly defined, they usually have the following structure:

```
# Where:
#   `<name>` = the test's name.

e2e-tests/
└── test-outputs/
    └── <package-manager>/<test-name>/<test-case-name>/  # test case directory
        ├── wasp-app/ # contains the Wasp app for that test
        └── ...
```

### Snapshot tests

We test Wasp application outputs primarily using snapshot tests.
Snapshot tests compare the current test outputs (`current` snapshot) against the expected test outputs (`golden` snapshot).

Snapshots are compared in two ways:

1. **By existence**: a file must exists in both the `current` and the `golden` snapshot.
2. **By content**: the file contents must be identical in both the `current` and the `golden` snapshot.

For more details, check out the `waspc/e2e-tests/SnapshotTest.hs` file.

Snapshot tests are executed in the `SnapshotDir`.
The `SnapshotDir`s are created in the `waspc/e2e-tests/test-outputs/snapshots/` directory.
While the exact files within a snapshot aren't strictly defined, they usually have the following structure:

```
# Where:
#   `<name>`          = the snapshot's name: the snapshot test's name, plus `-<package-manager>` for the small snapshots of the other package managers.
#   `<snapshot-type>` = `current` or `golden`.

e2e-tests/
└── test-outputs/
    └── snapshots/
        └── <name>-<snapshot-type>/  # snapshot directory, e.g. `wasp-build-current`, `wasp-build-golden`
            ├── wasp-app/ # contains the Wasp app for that snapshot test
            ├── ...
            └── snapshot-file-list.manifest # lists the files that should exist in the snapshot directory
```

#### Snapshots and package managers

The snapshot tests are the same in every run, whatever `WASP_E2E_TEST_PACKAGE_MANAGERS` says.
They need every package manager Wasp supports to be installed.

The snapshot tests create and build their apps with pnpm, so the `golden` snapshots hold what pnpm produces.

What a package manager decides is a handful of files: `package.json`, its lockfile and config files, the commands in `AGENTS.md`, and the install steps of the `Dockerfile`.
The `wasp-compile` snapshot test also runs with each other package manager, and compares those files against a small snapshot of its own, e.g. `wasp-compile-npm-golden` and `wasp-compile-npm-current`.

`mise run test:waspc:e2e:accept-all` updates all of them.
