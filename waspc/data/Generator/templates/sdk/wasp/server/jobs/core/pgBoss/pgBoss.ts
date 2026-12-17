import { reportUnexpectedServerError } from "@wasp/lib-sdk-core/node";
import PgBoss from "pg-boss";
import { config, env } from "../../../index.js";

const boss = createPgBoss();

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

  // Errors in pg-boss's own work, e.g. polling for Jobs or maintenance, which
  // no single Job owns.
  boss.on("error", (error) => {
    void reportUnexpectedServerError(error, { source: "jobExecutor" });
  });
  try {
    await boss.start().catch((error: unknown) => {
      throw new Error("pg-boss failed to start.", { cause: error });
    });
    await setUpJobs();
  } catch (error: unknown) {
    pgBossStatus = PgBossStatus.Error;
    throw error;
  }

  resolvePgBossStarted(boss);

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

async function setUpJobs(): Promise<void> {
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

function createPgBoss() {
  let pgBossNewOptions = {
    connectionString: config.databaseUrl,
  };

  // Add an escape hatch for advanced configuration of pg-boss to overwrite our defaults.
  if (env.PG_BOSS_NEW_OPTIONS) {
    try {
      pgBossNewOptions = JSON.parse(env.PG_BOSS_NEW_OPTIONS);
    } catch {
      console.error(
        "Environment variable PG_BOSS_NEW_OPTIONS was not parsable by JSON.parse()!",
      );
    }
  }

  return new PgBoss(pgBossNewOptions);
}
