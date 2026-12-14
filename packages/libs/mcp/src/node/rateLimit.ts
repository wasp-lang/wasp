// A fixed-window rate limit per connection, so one runaway agent can't lock
// the user out of their own app. Each server instance counts in its own memory.
import { RateLimiterMemory, RateLimiterRes } from "rate-limiter-flexible";

type RateLimiter = {
  /** Null when allowed, otherwise the seconds to wait. */
  hit(key: string): Promise<number | null>;
};

export type McpRateLimit = { windowMs?: number; max?: number };

export function createRateLimiter({
  windowMs = 60_000,
  max = 120,
}: McpRateLimit = {}): RateLimiter {
  const limiter = new RateLimiterMemory({
    points: max,
    duration: windowMs / 1000,
  });
  return {
    async hit(key) {
      try {
        await limiter.consume(key);
        return null;
      } catch (e) {
        if (!(e instanceof RateLimiterRes)) throw e;
        return Math.max(1, Math.ceil(e.msBeforeNext / 1000));
      }
    },
  };
}
