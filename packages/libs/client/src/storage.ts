export type DataStore = {
  getPrefixedKey(key: string): string;
  set(key: string, value: unknown): void;
  get(key: string): unknown;
  remove(key: string): void;
  clear(): void;
};

const createStorage =
  typeof window === "undefined" || !window.localStorage
    ? createMemoryDataStore
    : createLocalStorageDataStore;

export const storage = createStorage("wasp");

function createMemoryDataStore(prefix: string): DataStore {
  const store: Map<string, unknown> = new Map();

  function getPrefixedKey(key: string): string {
    return `${prefix}:${key}`;
  }

  return {
    getPrefixedKey,
    set(key, value) {
      store.set(getPrefixedKey(key), value);
    },
    get(key) {
      return store.get(getPrefixedKey(key));
    },
    remove(key) {
      store.delete(getPrefixedKey(key));
    },
    clear() {
      store.clear();
    },
  };
}

function createLocalStorageDataStore(prefix: string): DataStore {
  if (!window.localStorage) {
    throw new Error("Local storage is not available.");
  }

  function getPrefixedKey(key: string): string {
    return `${prefix}:${key}`;
  }

  return {
    getPrefixedKey,
    set(key, value) {
      localStorage.setItem(getPrefixedKey(key), JSON.stringify(value));
    },
    get(key) {
      const value = localStorage.getItem(getPrefixedKey(key));
      try {
        return value ? JSON.parse(value) : undefined;
      } catch (e: unknown) {
        return undefined;
      }
    },
    remove(key) {
      localStorage.removeItem(getPrefixedKey(key));
    },
    clear() {
      Object.keys(localStorage).forEach((key) => {
        // Match the namespace exactly, so keys like "wasp-theme" from the app
        // or another Wasp app on the same origin are left alone.
        if (key.startsWith(`${prefix}:`)) {
          localStorage.removeItem(key);
        }
      });
    },
  };
}
