import { useState } from "react";
import { slowCall, type OperationCallOptions } from "wasp/client/operations";
import { Button } from "../../../components/Button";
import { FeatureContainer } from "../../../components/FeatureContainer";

// Long enough for the timeout to pass before the call finishes.
const SLOW_CALL_DURATION_MS = 2000;
const SLOW_CALL_TIMEOUT_MS = 200;

export const SlowCallsPage = () => {
  const [callId, setCallId] = useState<string>();
  const [result, setResult] = useState<string>();

  async function call(durationMs: number, options?: OperationCallOptions) {
    const newCallId = crypto.randomUUID();
    setCallId(newCallId);
    setResult("Running");
    try {
      await slowCall({ callId: newCallId, durationMs }, options);
      setResult("Finished");
    } catch (error) {
      setResult(error instanceof Error ? error.name : String(error));
    }
  }

  return (
    <FeatureContainer>
      <div className="space-y-4">
        <h2 className="feature-title">Slow calls</h2>
        <div className="flex flex-wrap gap-2">
          <Button onClick={() => call(SLOW_CALL_DURATION_MS)}>
            Call without a timeout
          </Button>
          <Button
            onClick={() =>
              call(SLOW_CALL_DURATION_MS, { timeout: SLOW_CALL_TIMEOUT_MS })
            }
          >
            Call with a timeout
          </Button>
        </div>
        <dl className="card">
          <dt>Call ID</dt>
          <dd data-testid="call-id">{callId}</dd>
          <dt>Result</dt>
          <dd data-testid="result">{result}</dd>
        </dl>
      </div>
    </FeatureContainer>
  );
};
