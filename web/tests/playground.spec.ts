import AxeBuilder from "@axe-core/playwright";
import { expect, type Page, test } from "@playwright/test";

/** Opens the playground and waits for the language server to initialize. */
async function openPlayground(page: Page, hash = "") {
  await page.goto(`/playground${hash}`);
  await expect(page.locator("#status")).toHaveText("Ready", { timeout: 20_000 });
}

/** Replaces the editor's text by typing it, as a user would. */
async function replaceText(page: Page, text: string) {
  const editor = page.locator(".cm-content");
  await editor.click();
  await page.keyboard.press("ControlOrMeta+a");
  await page.keyboard.press("Delete");
  await page.keyboard.insertText(text);
}

test("the language server colors and checks the program", async ({ page }) => {
  await openPlayground(page);
  await expect(page.locator(".cm-content .hl-keyword").first()).toBeVisible();
  await replaceText(page, "fn main() {\n    missing;\n}\n");
  await expect(page.locator(".cm-lint-marker-error")).toHaveCount(1, { timeout: 5_000 });
});

test("every example checks without errors", async ({ page }) => {
  await openPlayground(page);
  const ids = await page
    .locator("#example option")
    .evaluateAll((options) => options.map((option) => (option as HTMLOptionElement).value));
  for (const id of ids.filter(Boolean)) {
    await page.locator("#example").selectOption(id);
    // Diagnostics are published after the client's sync delay.
    await page.waitForTimeout(1_200);
    await expect(page.locator(".cm-lint-marker-error"), `example ${id}`).toHaveCount(0);
  }
});

test("format rewrites the program", async ({ page }) => {
  await openPlayground(page);
  await replaceText(page, "fn   main( ) {let x=1;}\n");
  await page.getByRole("button", { name: "Format" }).click();
  await expect(page.locator(".cm-content")).toContainText("let x = 1;");
});

test("share links reopen the same program", async ({ page }) => {
  await openPlayground(page);
  await replaceText(page, "fn shared() {}\n");
  await page.getByRole("button", { name: "Share" }).click();
  await expect(page).toHaveURL(/#v1:/);
  const url = page.url();
  await page.goto("about:blank");
  await page.goto(url);
  await expect(page.locator(".cm-content")).toContainText("fn shared() {}");
});

test("quick fixes repair the program", async ({ page }) => {
  await openPlayground(page);
  await replaceText(page, "fn main() {\n    let a = 1\n    let b = a;\n}\n");
  await expect(page.locator(".cm-lint-marker-error")).toHaveCount(1, { timeout: 5_000 });
  // The cursor ends on the empty last line; move to the end of `let a = 1`.
  for (let line = 0; line < 3; line++) await page.keyboard.press("ArrowUp");
  await page.keyboard.press("End");
  await page.keyboard.press("ControlOrMeta+.");
  await expect(page.locator(".cm-content")).toContainText("let a = 1;");
});

for (const colorScheme of ["light", "dark"] as const) {
  test(`pages have no detectable accessibility violations (${colorScheme})`, async ({
    page,
  }) => {
    await page.emulateMedia({ colorScheme });
    for (const path of ["/", "/playground"]) {
      await page.goto(path);
      if (path === "/playground") {
        await expect(page.locator("#status")).toHaveText("Ready", { timeout: 20_000 });
      }
      const results = await new AxeBuilder({ page })
        .withTags(["wcag2a", "wcag2aa", "wcag21a", "wcag21aa", "wcag22aa"])
        .analyze();
      expect(results.violations, path).toEqual([]);
    }
  });
}
