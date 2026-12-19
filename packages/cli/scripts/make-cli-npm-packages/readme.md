# make-cli-npm-packages

A tool for creating platform-specific npm packages for distributing native executables. This tool generates the CLI npm package and multiple sub-packages, one for each target platform (OS/CPU/libc combination).

## Overview

This tool solves the problem of distributing native executables through npm. It creates:

1. **CLI package** - The package users install, which contains a CLI wrapper. Its source is `packages/cli`, the package this tool is part of. This tool adds the version, the versions of the Wasp packages it depends on, and the sub-package wiring.
2. **Sub-packages** - Platform-specific packages containing the actual executables

The CLI package uses npm's `optionalDependencies` to install the correct platform-specific sub-package based on the user's system. The CLI wrapper then detects and runs the appropriate executable.

## Architecture

### CLI package

- Contains a CLI wrapper (`packages/cli/src/`). `load-sub-package.ts` detects the current platform, and through a `data.json` file (injected at package generation time), finds and imports the matching sub-package.
- `run-wasp-cli.ts` executes the native binary with proper environment variables for the data directory
- Declares all sub-packages as optional dependencies (so all the other non-matching platforms doesn't cause installation failure)

### Sub-packages

- Platform-specific packages (e.g., `@wasp/cli-linux-x64-musl`)
- Each contains a tarball extracted with the native executable
- Uses npm's `os`, `cpu`, and `libc` fields to ensure correct installation

## Usage

Build the CLI wrapper first, since the tool copies its `dist/` into the CLI package:

```bash
pnpm --filter "@wasp/cli..." run build
```

Then run the tool:

```bash
node src/index.ts \
  --input-dir <path-to-input> \
  --output-dir <path-to-output>
```

### Options

- `-h, --help` - Show help and exit
- `--input-dir` (required) - Directory containing `data.json` and tarballs
- `--output-dir` (required) - Directory where packages will be created
- `--sub-package-name` - Template for sub-package names (default: `@wasp/cli-$os-$cpu-$libc`)
  - Must include placeholders: `$os`, `$cpu`, `$libc`

### Input Format

The input directory must contain a `data.json` file with the following structure:

```json
{
  "version": "1.0.0",
  "tarballs": [
    {
      "fileName": "path/to/waspc-darwin-arm64-cli.tar.gz",
      "target": { "os": "darwin", "cpu": "arm64" }
    },
    {
      "fileName": "path/to/waspc-linux-x64-musl-cli.tar.gz",
      "target": { "os": "linux", "cpu": "x64", "libc": "musl" }
    }
  ]
}
```

Each tarball entry specifies:

- `fileName` - Path to the tarball (relative to input-dir)
- `target` - Object of `{os, cpu, libc?}` identifying the platform

### Output

The tool creates:

1. One directory per sub-package, containing:
   - `package.json` with platform constraints
   - `main.js` entry point
   - Extracted tarball contents
2. One directory for the CLI package, containing:
   - `package.json` (from `packages/cli/package.json`) with all sub-packages as optional dependencies
   - `dist/`, the built CLI wrapper
   - `data.json` with sub-package metadata

You can then run `npm publish` in each package directory to publish them to npm.

## Development

The generator script is written in TypeScript. It is run through the native Node.js TypeScript support in v22.18+, so no compilation step is needed.

The sub-package template is in the `templates/` directory and the CLI package source is `packages/cli/`. You can modify them as needed to change the behavior of the generated packages. The sub-package template is regular JavaScript with JSDoc comments for type hinting, and the CLI package is TypeScript.
