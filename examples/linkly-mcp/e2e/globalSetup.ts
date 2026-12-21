import { chromium } from "@playwright/test";
import { APP_URL } from "./env";

// Playwright already waits for the app. We load it once so Vite finishes
// optimizing dependencies before any test fills in a form (a dependency
// re-optimization reloads the page).
export default async function globalSetup() {
  const browser = await chromium.launch();
  const page = await browser.newPage();
  for (const path of ["/", "/login", "/signup", "/links", "/links/new"]) {
    await page.goto(`${APP_URL}${path}`);
    await page.waitForLoadState("networkidle");
  }
  await page.waitForTimeout(1500);
  await browser.close();
}
