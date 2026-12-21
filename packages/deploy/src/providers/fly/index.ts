import { Command, Option } from "commander";
import { WaspCliExe, WaspProjectDir } from "../../common/brandedTypes.js";
import { addTwoServicesOptions } from "../../common/singleService.js";
import {
  assertValidWaspProject,
  assertWaspProjectDirIsAbsoluteAndPresent,
} from "../../common/waspProject.js";
import { cmd as cmdFn } from "./commands/cmd/cmd.js";
import { createDb as createDbFn } from "./commands/createDb/createDb.js";
import { deploy as deployFn } from "./commands/deploy/deploy.js";
import { launch as launchFn } from "./commands/launch/launch.js";
import { setup as setupFn } from "./commands/setup/setup.js";
import { assertRegionIsValid, ensureFlyReady } from "./flyCli.js";
import {
  assertFlyTomlDirIsAbsoluteAndPresent,
  assertNoTwoServicesTomlFiles,
} from "./tomlFile.js";

// Pinned to the same Postgres major as Wasp's dev database (keep in sync with
// Wasp.Db.Postgres.defaultPostgresDockerImageSpec). Without an explicit image,
// flyctl uses a server-side default that Fly can bump across majors
// (wasp-lang/wasp#4564).
const defaultDbImage = "flyio/postgres-flex:18";

class FlyCommand extends Command {
  addBasenameArgument(): this {
    return this.argument(
      "<basename>",
      "base app name to use on Fly.io (must be unique)",
    );
  }
  addRegionArgument(): this {
    return this.argument(
      "<region>",
      "3 letter deployment region to use on Fly.io",
      (region) => region.toLowerCase(),
    );
  }
  addDbOptions(): this {
    return this.option(
      "--db-vm-size <vmSize>",
      "Fly Postgres VM size",
      "shared-cpu-1x",
    )
      .option("--db-vm-memory <vmMemory>", "Fly Postgres VM memory in MB")
      .option("--db-vm-cpus <vmCpus>", "Fly Postgres VM CPU count")
      .option("--db-vm-cpu-kind <vmCpuKind>", "Fly Postgres VM CPU kind")
      .option(
        "--db-initial-cluster-size <initialClusterSize>",
        "Fly Postgres initial cluster size",
        "1",
      )
      .option(
        "--db-volume-size <volumeSize>",
        "Fly Postgres volume size in GB",
        "1",
      )
      .option(
        "--db-image <dbImage>",
        "Fly Postgres Docker image",
        defaultDbImage,
      );
  }
  addLocalBuildOption(): this {
    return this.option(
      "--build-locally",
      "build Docker containers locally instead of remotely",
      false,
    );
  }
  addSecretsOptions(): this {
    function collect(value: string, previous: string[]) {
      return previous.concat([value]);
    }
    return this.option(
      "--server-secret <serverSecret>",
      "secret to set on the app (of form FOO=BAR)",
      collect,
      [],
    );
  }
}

const flyLaunchCommand = makeFlyLaunchCommand();

export const flySetupCommand = makeFlySetupCommand();

export const createFlyDbCommand = makeCreateFlyDbCommand();

export const flyDeployCommand = makeFlyDeployCommand();

export const executeFlyCommand = makeExecuteFlyCommand();

export function createFlyCommand(): Command {
  const fly = new Command("fly")
    .description("Create and deploy Wasp apps on Fly.io")
    .addCommand(flyLaunchCommand)
    .addCommand(flySetupCommand)
    .addCommand(createFlyDbCommand)
    .addCommand(flyDeployCommand)
    .addCommand(executeFlyCommand)
    .allowUnknownOption();

  // Add global options and hooks to all commands.
  // Add these hooks before any command-specific ones so they run first.
  // NOTE: When we add another provider, consider pulling `--wasp-exe` and `--wasp-project-dir`
  // up as a global option that every provider can use (if possible).
  fly.commands.forEach((cmd) => {
    cmd
      .addOption(
        new Option(
          "--wasp-exe <path>",
          "Wasp executable (either on PATH or absolute path)",
        )
          .hideHelp()
          .makeOptionMandatory(),
      )
      .addOption(
        new Option(
          "--wasp-project-dir <dir>",
          "absolute path to Wasp project dir",
        )
          .hideHelp()
          .makeOptionMandatory(),
      )
      .option(
        "--fly-toml-dir <dir>",
        "absolute path to dir where fly.toml files live",
      )
      .option("--org <org>", "Fly org to use (with commands that support it)")
      .hook("preAction", async (cmd) => {
        const { waspProjectDir, waspExe, flyTomlDir } = cmd.opts<{
          waspProjectDir: WaspProjectDir;
          waspExe: WaspCliExe;
          flyTomlDir?: string;
        }>();

        assertWaspProjectDirIsAbsoluteAndPresent(waspProjectDir);
        if (flyTomlDir !== undefined) {
          assertFlyTomlDirIsAbsoluteAndPresent(flyTomlDir);
        }
        assertNoTwoServicesTomlFiles({ flyTomlDir, waspProjectDir });

        await ensureFlyReady();
        await assertValidWaspProject(waspProjectDir, waspExe);
      });
  });

  [flyLaunchCommand, flySetupCommand, flyDeployCommand].forEach(
    addTwoServicesOptions,
  );

  // Add command-specific hooks.
  flyLaunchCommand.hook("preAction", (_thisCommand, actionCommand) =>
    assertRegionIsValid(actionCommand.processedArgs[1]),
  );
  flySetupCommand.hook("preAction", (_thisCommand, actionCommand) =>
    assertRegionIsValid(actionCommand.processedArgs[1]),
  );
  createFlyDbCommand.hook("preAction", (_thisCommand, actionCommand) =>
    assertRegionIsValid(actionCommand.processedArgs[0]),
  );

  return fly;
}

function makeFlyLaunchCommand(): Command {
  return new FlyCommand("launch")
    .description(
      "Launch a new app on Fly.io (calls setup, create-db, and deploy)",
    )
    .addBasenameArgument()
    .addRegionArgument()
    .addDbOptions()
    .addLocalBuildOption()
    .addSecretsOptions()
    .action(launchFn);
}

function makeFlySetupCommand(): Command {
  return new FlyCommand("setup")
    .description("Set up a new app on Fly.io (this does not deploy it)")
    .addBasenameArgument()
    .addRegionArgument()
    .addSecretsOptions()
    .action(setupFn);
}

function makeFlyDeployCommand(): Command {
  return new FlyCommand("deploy")
    .description("(Re-)Deploy existing app to Fly.io")
    .addLocalBuildOption()
    .action(deployFn);
}

function makeExecuteFlyCommand(): Command {
  return new FlyCommand("cmd")
    .description("Run arbitrary flyctl commands for your app")
    .argument("<cmd...>", "flyctl command to run in the app's context")
    .addOption(
      // From when the client was a separate app. We still accept the server, as
      // that's the app that remains.
      new Option("--context <context>").choices(["server"]).hideHelp(),
    )
    .action(cmdFn)
    .allowUnknownOption();
}

function makeCreateFlyDbCommand(): Command {
  return new FlyCommand("create-db")
    .description("Creates a Postgres DB and attaches it to the app")
    .addRegionArgument()
    .addDbOptions()
    .action(createDbFn);
}
