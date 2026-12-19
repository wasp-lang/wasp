import { afterEach, describe, expect, it, vi } from "vitest";

describe("storage", () => {
  afterEach(() => {
    vi.unstubAllGlobals();
    vi.resetModules();
  });

  it("clears only the keys in Wasp's namespace", async () => {
    const localStorage = createFakeLocalStorage();
    vi.stubGlobal("localStorage", localStorage);
    vi.stubGlobal("window", { localStorage });
    vi.resetModules();

    const { storage } = await import("../src/storage");

    storage.set("sessionId", "abc");
    localStorage.setItem("wasp-theme", "dark");
    localStorage.setItem("other-app:setting", "keep");

    storage.clear();

    expect(localStorage.getItem("wasp:sessionId")).toBeNull();
    expect(localStorage.getItem("wasp-theme")).toBe("dark");
    expect(localStorage.getItem("other-app:setting")).toBe("keep");
  });
});

// A minimal `localStorage` whose stored keys are own enumerable properties,
// like the browser's `Storage`, so `Object.keys` sees them.
function createFakeLocalStorage() {
  return {
    getItem(key: string): string | null {
      const value = (this as Record<string, unknown>)[key];
      return typeof value === "string" ? value : null;
    },
    setItem(key: string, value: string): void {
      Object.defineProperty(this, key, {
        value,
        enumerable: true,
        configurable: true,
        writable: true,
      });
    },
    removeItem(key: string): void {
      delete (this as Record<string, unknown>)[key];
    },
  };
}
