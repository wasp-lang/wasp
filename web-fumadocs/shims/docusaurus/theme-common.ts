import { useTheme } from "fumadocs-ui/provider/base";

export function useColorMode() {
  const { resolvedTheme } = useTheme();
  return { colorMode: resolvedTheme === "dark" ? "dark" : "light" };
}
