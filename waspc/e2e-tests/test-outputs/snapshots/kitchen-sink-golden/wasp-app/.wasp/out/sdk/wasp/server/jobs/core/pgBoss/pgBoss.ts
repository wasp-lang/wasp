import { reportUnexpectedServerError } from "@wasp/lib-server";
import PgBoss from "pg-boss";
import { config, env } from "../../../index.js";

// PRIVATE API
export type JobSetup = {
  jobName: string;
  setUp: (boss: PgBoss) => Promise<void>;
};

const STOP_TIMEOUT_MS = {
  // The server's shutdown timeout has to be longer than this.
  production: 20_000,
  // Changes to the server's code have to wait for this.
  development: 5_000,
};

type PgBossStarted = {
  promise: Promise<PgBoss>;
  resolve: (boss: PgBoss) => void;
};

let pgBossStarted = makePgBossStarted();
let activeJobCount = 0;

// PRIVATE API
/**
 * Resolves once pg-boss has started. Code that wants to access pg-boss must
 * wait for it. It stays pending if pg-boss fails to start.
 */
export function getStartedPgBoss(): Promise<PgBoss> {
  return pgBossStarted.promise;
}

// PRIVATE API
/**
 * Prepares the target PostgreSQL database, begins job monitoring, and sets up
 * the Jobs.
 * If the required database objects do not exist in the specified database,
 * `boss.start()` will automatically create them.
 * Ref: https://github.com/timgit/pg-boss/blob/master/docs/readme.md#start
 *
 * After making this call, we can send pg-boss jobs and they will be persisted and acted upon.
 * To start it again (e.g. when the server's code changes), stop it first.
 * It throws when pg-boss fails to start or a Job can't be set up.
 */
export async function startPgBoss(
  jobSetups: JobSetup[],
): Promise<{ stop: () => Promise<void> }> {
  console.log("Starting pg-boss...");

  const boss = await startNewPgBoss();
  try {
    await setUpJobs(boss, jobSetups);
  } catch (error: unknown) {
    await stopPgBoss(boss);
    throw error;
  }
  pgBossStarted.resolve(boss);

  console.log("pg-boss started!");

  return {
    stop: async () => {
      await stopPgBoss(boss);
      pgBossStarted = makePgBossStarted();
    },
  };
}

// PRIVATE API
/** Lets pg-boss know which Jobs it has to wait for when it stops. */
export async function runAsActiveJob<T>(runJob: () => Promise<T>): Promise<T> {
  activeJobCount++;
  try {
    return await runJob();
  } finally {
    activeJobCount--;
  }
}

/** Waits for the running Jobs, up to a limit. */
async function stopPgBoss(boss: PgBoss): Promise<void> {
  // `stop` can return before pg-boss has stopped.
  const stopped = new Promise((resolve) => boss.once("stopped", resolve));
  await boss.stop({
    // Without it, pg-boss keeps its database connections open.
    destroy: true,
    // A graceful stop takes at least a second, even with no running Jobs.
    // In development, that would slow down every change to the server.
    graceful: !config.isDevelopment || activeJobCount > 0,
    timeout: STOP_TIMEOUT_MS[config.env],
  });
  await stopped;
}

async function startNewPgBoss(): Promise<PgBoss> {
  try {
    const boss = new PgBoss(getPgBossOptions());
    // Errors in pg-boss's own work, e.g. polling for Jobs or maintenance, which
    // no single Job owns.
    boss.on("error", (error) => {
      void reportUnexpectedServerError(error, { source: "jobExecutor" });
    });
    await boss.start();
    return boss;
  } catch (error: unknown) {
    throw new Error("pg-boss failed to start.", { cause: error });
  }
}

async function setUpJobs(boss: PgBoss, jobSetups: JobSetup[]): Promise<void> {
  await Promise.all(
    jobSetups.map(async ({ jobName, setUp }) => {
      try {
        await setUp(boss);
      } catch (error: unknown) {
        throw new Error(`Failed to set up the "${jobName}" Job.`, {
          cause: error,
        });
      }
    }),
  );
}

function makePgBossStarted(): PgBossStarted {
  let resolve!: PgBossStarted["resolve"];
  const promise = new Promise<PgBoss>((resolvePromise) => {
    resolve = resolvePromise;
  });
  return { promise, resolve };
}

function getPgBossOptions(): PgBoss.ConstructorOptions {
  // An escape hatch for advanced configuration of pg-boss, which replaces our
  // defaults.
  if (!env.PG_BOSS_NEW_OPTIONS) {
    return { connectionString: config.databaseUrl };
  }
  try {
    return JSON.parse(env.PG_BOSS_NEW_OPTIONS);
  } catch {
    // We don't pass on the parse error, because it can quote sensitive data
    // from the value, like a password.
    throw new Error(
      "The PG_BOSS_NEW_OPTIONS environment variable isn't valid JSON.",
    );
  }
}
