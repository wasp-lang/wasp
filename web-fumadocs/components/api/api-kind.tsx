import type { ApiInfo } from "@/lib/source";

const KIND_LETTERS: Record<ApiInfo["kind"], string> = {
  class: "C",
  component: "<>",
  enum: "E",
  function: "ƒ",
  interface: "T",
  type: "T",
  variable: "V",
};

export function ApiKindIcon({ kind }: { kind: ApiInfo["kind"] }) {
  return (
    <span className="api-kind-icon" data-kind={kind} aria-hidden>
      {KIND_LETTERS[kind]}
    </span>
  );
}

export function ApiHeader({ kind, experimental }: ApiInfo) {
  return (
    <div className="text-fd-muted-foreground me-2 flex items-center gap-2 text-sm">
      <ApiKindIcon kind={kind} />
      <span className="capitalize">{kind}</span>
      {experimental && <span className="api-label">Experimental</span>}
    </div>
  );
}
