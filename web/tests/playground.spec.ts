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

test("the compiler output links back to the source", async ({ page }) => {
  await openPlayground(page);
  await replaceText(page, "fn main() {\n    missing;\n}\n");
  const output = page.locator("#output-report");
  await expect(output).toContainText("unresolved symbol `missing`", { timeout: 5_000 });
  await expect(page.locator("#output-summary")).toHaveText(
    "error: could not check main.cmps due to 1 previous error",
  );
  await expect(page.locator("#counts")).toHaveText("1 error, 0 warnings");

  await output.getByRole("link", { name: "main.cmps:2:5" }).click();
  await expect(page.locator("#cursor")).toHaveText("Ln 2, Col 5");
  await expect(page.locator(".out-current")).toHaveCount(1);

  await page.locator(".cm-content").click();
  await page.keyboard.press("ControlOrMeta+Home");
  await output.getByRole("link", { name: /unresolved symbol/ }).click();
  await expect(page.locator("#cursor")).toHaveText("Ln 2, Col 12");
});

test("diagnostic codes open their explanation in the output", async ({ page }) => {
  await openPlayground(page);
  await replaceText(page, "fn main() {\n    let a = 1;\n    a = 2;\n}\n");
  const output = page.locator("#output");
  const prompt = page.locator("#output-prompt");
  const heading = output.getByRole("heading", { level: 3, name: /^E0004: Cannot reassign/ });

  await output.getByRole("link", { name: "Explain E0004", exact: true }).click({ timeout: 5_000 });
  await expect(prompt).toHaveText("$ compose explain E0004");
  await expect(heading).toBeVisible();
  await expect(page.locator("#output-explanation")).toBeFocused();
  const results = await new AxeBuilder({ page })
    .include("#output")
    .withTags(["wcag2a", "wcag2aa", "wcag21a", "wcag21aa", "wcag22aa"])
    .analyze();
  expect(results.violations).toEqual([]);

  await page.keyboard.press("Escape");
  await expect(prompt).toHaveText("$ compose check main.cmps");
  await expect(output.getByRole("link", { name: "Explain E0004", exact: true })).toBeFocused();

  await output.getByRole("link", { name: "compose explain E0004" }).click();
  await expect(heading).toBeVisible();
  await output.getByRole("button", { name: "Back to check" }).click();
  await expect(output.getByRole("link", { name: "compose explain E0004" })).toBeFocused();
  await expect(heading).toHaveCount(0);
});

test("the divider resizes the output from the keyboard", async ({ page }) => {
  await openPlayground(page);
  const divider = page.getByRole("separator", { name: "Resize the compiler output" });
  const before = Number(await divider.getAttribute("aria-valuenow"));
  await divider.focus();
  await page.keyboard.press("ArrowLeft");
  await expect(divider).toHaveAttribute("aria-valuenow", String(before + 5));
});

// Feature examples check cleanly; each mistake example shows exactly the
// problems its comments describe, so a change in recovery or wording shows up here.
const EXPECTED_PROBLEMS: Record<string, string> = {
  tour: "0 errors, 0 warnings",
  inference: "0 errors, 0 warnings",
  interfaces: "0 errors, 0 warnings",
  functions: "0 errors, 0 warnings",
  generics: "0 errors, 0 warnings",
  "type-errors": "5 errors, 0 warnings",
  "syntax-errors": "4 errors, 0 warnings",
  "interface-errors": "3 errors, 1 warning",
};

test("every example shows the problems it is meant to", async ({ page }) => {
  await openPlayground(page);
  const ids = await page
    .locator("#example option")
    .evaluateAll((options) => options.map((option) => (option as HTMLOptionElement).value));
  expect(ids.filter(Boolean)).toEqual(Object.keys(EXPECTED_PROBLEMS));
  for (const [id, problems] of Object.entries(EXPECTED_PROBLEMS)) {
    await page.locator("#example").selectOption(id);
    // Consecutive examples can expect the same counts, so wait out the
    // report delay rather than accept the previous example's report.
    await page.waitForTimeout(1_200);
    await expect(page.locator("#counts"), `example ${id}`).toHaveText(problems, { timeout: 5_000 });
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
