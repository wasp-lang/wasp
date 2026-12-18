export type ScopeDefinition = {
  label: string;
  description?: string;
  implies?: readonly string[];
};

export type ScopeDefinitions = Readonly<Record<string, ScopeDefinition>>;

export type ScopeOption = {
  scope: string;
  label: string;
  description?: string;
  implies: string[];
};

export function normalizeScopes(
  definitions: ScopeDefinitions,
  scopes: Iterable<string>,
): string[] {
  const requested = new Set(scopes);
  return Object.keys(definitions).filter((scope) => requested.has(scope));
}

export function expandScopes(
  definitions: ScopeDefinitions,
  scopes: Iterable<string>,
): string[] {
  const expanded = new Set<string>();
  const visit = (scope: string) => {
    if (expanded.has(scope) || !(scope in definitions)) {
      return;
    }
    expanded.add(scope);
    for (const implied of definitions[scope]?.implies ?? []) {
      visit(implied);
    }
  };
  for (const scope of scopes) {
    visit(scope);
  }
  return normalizeScopes(definitions, expanded);
}

export function capScopes(
  definitions: ScopeDefinitions,
  chosen: Iterable<string>,
  ceiling: Iterable<string>,
): string[] {
  const allowed = new Set(expandScopes(definitions, ceiling));
  return expandScopes(definitions, chosen).filter((scope) =>
    allowed.has(scope),
  );
}

export function toggleScope(
  definitions: ScopeDefinitions,
  selected: readonly string[],
  scope: string,
  isChecked: boolean,
): string[] {
  if (isChecked) {
    return expandScopes(definitions, [...selected, scope]);
  }
  return normalizeScopes(
    definitions,
    selected.filter(
      (candidate) =>
        candidate !== scope &&
        !expandScopes(definitions, [candidate]).includes(scope),
    ),
  );
}
