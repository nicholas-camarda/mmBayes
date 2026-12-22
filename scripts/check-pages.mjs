import assert from "node:assert/strict";
import { chromium } from "@playwright/test";
import { pathToFileURL } from "node:url";

const root = process.argv[2] || pathToFileURL("_site/index.html").href;
const browser = await chromium.launch();
try {
  for (const width of [390, 1440]) {
    const page = await browser.newPage({
      viewport: { width, height: 920 },
      colorScheme: width === 390 ? "light" : "dark",
    });
    page.setDefaultTimeout(10000);
    const errors = [];
    page.on("pageerror", (e) => errors.push(e.message));
    page.on("requestfailed", (r) => {
      if (new URL(r.url()).origin === new URL(root).origin)
        errors.push(r.url());
    });
    page.on("response", (r) => {
      if (new URL(r.url()).origin === new URL(root).origin && r.status() >= 400)
        errors.push(r.url());
    });
    await page.goto(root);
    const menu = page.getByRole("combobox", { name: /Strategy/ });
    await page.locator(".strategy-control").waitFor();
    assert.equal(page.url(), new URL("output/app/index.html", root).href);
    assert.equal(await menu.inputValue(), "");
    for (const [size, count] of [
      [500, 15],
      [50, 12],
      [10, 6],
    ]) {
      if (!(await menu.isVisible())) await page.locator(".strategy-control>button").click();
      await menu.selectOption(String(size));
      await page.getByText("Show pool pair", { exact: true }).click();
      await page
        .getByText(count + " of 126 picks changed", { exact: true })
        .waitFor();
      assert.equal(await page.locator(".bb-strategy .why").count(), count);
    }
    // Wait for the asynchronous save before simulating a returning visitor.
    await page.waitForFunction(() => {
      const key = "mmbayes-entries-2026";
      return localStorage.getItem(key) && !sessionStorage.getItem(key);
    });
    await page.reload();
    await page.getByText("6 of 126 picks changed", { exact: true }).waitFor();
    await page.locator(".strategy-control>button").click();
    assert.equal(await menu.inputValue(), "10");
    assert.equal(await page.locator(".is-strategy").count(), 5);
    assert.ok(
      await page.evaluate(
        () => document.documentElement.scrollWidth <= innerWidth,
      ),
    );
    await page.getByText("View changes", { exact: true }).click();
    await page.getByText("Close calls", { exact: true }).click();
    await page.getByText("Strategy changes", { exact: true }).click();
    await page.locator(".bb-strategy button:has(.bb-switch-row)").last().click();
    await page
      .locator('.bb-game.is-selected[data-game="South|Round of 64|2"]')
      .waitFor();
    if (width === 390)
      await page.getByRole("button", { name: "Close", exact: true }).click();
    await page.locator(".entry-tools summary").click();
    const download = page.waitForEvent("download");
    await page.getByText("Download picks", { exact: true }).click();
    assert.equal(await (await download).failure(), null);
    await page.getByRole("link", { name: "Diagnostics" }).click();
    await page.getByRole("heading", { name: "2026 model evidence" }).waitFor();
    await page.getByRole("link", { name: "Bracket", exact: true }).click();
    await page.locator(".strategy-control").waitFor();
    assert.deepEqual(errors, []);
    console.log(
      width,
      "passed launch, pool pairs, reload, comparison, download and diagnostics",
    );
    await page.close();
  }
} finally {
  await browser.close();
}
