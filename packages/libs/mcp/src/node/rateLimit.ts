import { RateLimiterMemory, RateLimiterRes } from "rate-limiter-flexible";
import { MINUTE_MS, SECOND_MS } from "./time";

export type McpRateLimit = {
  windowMs?: number;
  max?: number;
};

export type RateLimitConsumeResult =
  | { status: "allowed" }
  | { status: "limited"; retryAfterSeconds: number };

export type RateLimiter = {
  consume(key: string): Promise<RateLimitConsumeResult>;
};

export function createRateLimiter({
  windowMs = MINUTE_MS,
  max = 120,
}: McpRateLimit = {}): RateLimiter {
  const limiter = new RateLimiterMemory({
    points: max,
    duration: windowMs / SECOND_MS,
  });

  return {
    async consume(key) {
      try {
        await limiter.consume(key);
        return { status: "allowed" };
      } catch (e) {
        if (!(e instanceof RateLimiterRes)) {
          throw e;
        }
        return {
          status: "limited",
          retryAfterSeconds: Math.max(1, Math.ceil(e.msBeforeNext / SECOND_MS)),
        };
      }
    },
  };
}
