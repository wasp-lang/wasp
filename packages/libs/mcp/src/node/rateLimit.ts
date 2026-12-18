import { RateLimiterMemory, RateLimiterRes } from "rate-limiter-flexible";
import { SECOND_MS } from "./time";

export type McpRateLimit = {
  maxRequests?: number;
  windowSeconds?: number;
};

export type RateLimitConsumeResult =
  | { status: "allowed" }
  | { status: "limited"; retryAfterSeconds: number };

export type RateLimiter = {
  consume(key: string): Promise<RateLimitConsumeResult>;
};

export function createOptionalRateLimiter(
  rateLimit: McpRateLimit | null,
): RateLimiter | null {
  return rateLimit ? createRateLimiter(rateLimit) : null;
}

export function createRateLimiter({
  maxRequests = 120,
  windowSeconds = 60,
}: McpRateLimit = {}): RateLimiter {
  const limiter = new RateLimiterMemory({
    points: maxRequests,
    duration: windowSeconds,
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
