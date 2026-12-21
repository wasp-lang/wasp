import { reportUnexpectedServerError } from "@wasp/lib-sdk-core/node";
import PgBoss from "pg-boss";
import { config, env } from "../../../index.js";

let resolvePgBossStarted: (boss: PgBoss) => void;
// PRIVATE API
/**
 * Resolves once pg-boss has started. Code that wants to access pg-boss must
 * wait for it. It stays pending if pg-boss fails to start.
 */
export const pgBossStarted = new Promise<PgBoss>((resolve) => {
  resolvePgBossStarted = resolve;
});

enum PgBossStatus {
  Unstarted = "Unstarted",
  Starting = "Starting",
  Started = "Started",
  Error = "Error",
}

let pgBossStatus: PgBossStatus = PgBossStatus.Unstarted;

type JobSetup = {
  jobName: string;
  setUp: (boss: PgBoss) => Promise<void>;
};

const jobSetups: JobSetup[] = [];

// PRIVATE API
/**
 * Prepares the target PostgreSQL database, begins job monitoring, and runs
 * every queued Job setup.
 * If the required database objects do not exist in the specified database,
 * `boss.start()` will automatically create them.
 * Ref: https://github.com/timgit/pg-boss/blob/master/docs/readme.md#start
 *
 * After making this call, we can send pg-boss jobs and they will be persisted and acted upon.
 * This should only be called once.
 * It throws when pg-boss fails to start or a Job can't be set up.
 */
export async function startPgBoss(): Promise<void> {
  // Ensure pg-boss can only be started once.
  if (pgBossStatus !== PgBossStatus.Unstarted) {
    return;
  }
  pgBossStatus = PgBossStatus.Starting;
  console.log("Starting pg-boss...");

  try {
    const boss = await startNewPgBoss();
    await setUpJobs(boss);
    resolvePgBossStarted(boss);
  } catch (error: unknown) {
    pgBossStatus = PgBossStatus.Error;
    throw error;
  }

  console.log("pg-boss started!");
  pgBossStatus = PgBossStatus.Started;
}

// PRIVATE API
/**
 * Queues the setup of a Job's worker and schedule, which runs when pg-boss
 * starts. Throws if pg-boss has already started.
 */
export function queueJobSetup(jobName: string, setUp: JobSetup["setUp"]): void {
  if (pgBossStatus !== PgBossStatus.Unstarted) {
    throw new Error(`Can't set up the "${jobName}" Job after pg-boss started.`);
  }
  jobSetups.push({ jobName, setUp });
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

async function setUpJobs(boss: PgBoss): Promise<void> {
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
