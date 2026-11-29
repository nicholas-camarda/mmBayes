const { test, expect } = require("@playwright/test");
const fs = require("node:fs");
const os = require("node:os");
const path = require("node:path");

const repoRoot = path.resolve(__dirname, "..");
const distDir = path.join(repoRoot, "frontend", "dist");

function stageApp() {
  const stageDir = fs.mkdtempSync(path.join(os.tmpdir(), "mmbayes-frontend-e2e-"));
  fs.cpSync(distDir, stageDir, { recursive: true });
  const bracket = fs.readFileSync(
    path.join(repoRoot, "tests", "fixtures", "dashboard_payload_bracket.json"),
    "utf8",
  );
  const technical = fs.readFileSync(
    path.join(repoRoot, "tests", "fixtures", "dashboard_payload_technical.json"),
    "utf8",
  );
  const technicalPayload = JSON.parse(technical);

  technicalPayload.championship_totals = technicalPayload.championship_totals ?? {
    candidate_summaries: [
      {
        candidate_id: 1,
        championship_matchup: "West_01_2025 vs Midwest_01_2025",
        recommended_tiebreaker_points: 143,
        predicted_total_median: 142.5,
      },
    ],
    championship_distribution: [
      { candidate_id: 1, total_points: 140, probability: 0.24 },
      { candidate_id: 1, total_points: 145, probability: 0.31 },
    ],
    scale: {
      min_total: 130,
      max_total: 155,
      max_probability: 0.31,
    },
  };
  fs.writeFileSync(
    path.join(stageDir, "dashboard_payloads.js"),
    `window.__MMBAYES_PAYLOADS__ = {"bracket": ${bracket}, "technical": ${JSON.stringify(technicalPayload)}};`,
  );
  return stageDir;
}

async function expectElementBox(locator, minimumWidth = 20, minimumHeight = 20) {
  await expect(locator).toBeVisible();
  const box = await locator.boundingBox();
  expect(box).toBeTruthy();
  expect(box.width).toBeGreaterThan(minimumWidth);
  expect(box.height).toBeGreaterThan(minimumHeight);
}

async function expectSvgHasVisibleContent(locator) {
  await expectElementBox(locator, 200, 120);
  const stats = await locator.evaluate((svg) => ({
    textCount: svg.querySelectorAll("text").length,
    shapeCount: svg.querySelectorAll("rect,path,line,circle,polyline,polygon").length,
  }));
  expect(stats.textCount).toBeGreaterThan(5);
  expect(stats.shapeCount).toBeGreaterThan(10);
}

function collectBrowserErrors(page) {
  const errors = [];
  page.on("pageerror", (err) => errors.push(String(err)));
  page.on("console", (msg) => {
    if (msg.type() === "error") errors.push(msg.text());
  });
  return errors;
}

test.describe("static frontend dashboards", () => {
  test.skip(!fs.existsSync(distDir), "frontend/dist missing; run `npm run build` in frontend/ first");

  test("technical page renders fixture payload offline over file://", async ({ page }) => {
    const stageDir = stageApp();
    await page.goto(`file://${path.join(stageDir, "technical.html")}`);
    await expect(page.getByRole("heading", { name: /technical bracket dashboard/i })).toBeVisible();
    await page.locator("details.collapsible-panel summary", { hasText: "Decision summary" }).click();
    await expect(page.getByTestId("decision-summary")).toBeVisible();
    await expect(page.getByTestId("compare-workspace")).toBeVisible();
    await expect(page.getByTestId("backtest-panel")).toBeVisible();
    await expect(page.getByTestId("calibration-chart")).toBeVisible();
    await expect(page.getByTestId("ranked-decisions-board")).toBeVisible();
    const boardBox = await page.getByTestId("ranked-decisions-board").boundingBox();
    expect(boardBox).toBeTruthy();
    expect(boardBox.height).toBeGreaterThan(280);
    await expect(page.getByTestId("live-performance-panel")).toBeVisible();
  });

  test("technical React app covers compare, calibration, and backtest", async ({
    page,
  }) => {
    const errors = collectBrowserErrors(page);
    await page.setViewportSize({ width: 1320, height: 960 });
    const stageDir = stageApp();
    await page.goto(`file://${path.join(stageDir, "technical.html")}`, { waitUntil: "domcontentloaded" });

    await expect(page.getByRole("heading", { name: /technical bracket dashboard/i })).toBeVisible();
    await expect(page.getByTestId("compare-workspace")).toBeVisible();
    await expect(page.getByTestId("ranked-decisions-board")).toBeVisible();
    await expect(page.getByTestId("candidate-differences-board")).toBeVisible();
    await expect(page.getByTestId("candidate-differences-table")).toHaveCount(1);
    await expect(page.getByTestId("live-performance-panel")).toBeVisible();
    await expect(page.getByTestId("backtest-panel")).toBeVisible();
    await expect(page.getByTestId("calibration-chart")).toBeVisible();
    await page
      .locator("details.collapsible-panel summary", { hasText: "Championship tiebreaker comparison" })
      .click();
    await expect(page.getByTestId("championship-totals")).toBeVisible();

    expect(errors).toEqual([]);
  });

  test("synced output app renders the real checked-in payload bundle", async ({ page }) => {
    const outputAppDir = path.join(repoRoot, "output", "app");
    for (const requiredFile of ["index.html", "technical.html", "dashboard_payloads.js"]) {
      expect(fs.existsSync(path.join(outputAppDir, requiredFile))).toBeTruthy();
    }

    const errors = collectBrowserErrors(page);
    await page.goto(`file://${path.join(outputAppDir, "index.html")}`, { waitUntil: "domcontentloaded" });
    await expect(page.locator(".bb-region .bb-game")).toHaveCount(60);

    await page.goto(`file://${path.join(outputAppDir, "technical.html")}`, { waitUntil: "domcontentloaded" });
    await expect(page.getByRole("heading", { name: /technical bracket dashboard/i })).toBeVisible();
    await expect(page.getByTestId("compare-workspace")).toBeVisible();

    expect(errors).toEqual([]);
  });

  test("payload load failures render visible errors instead of a blank app", async ({ page }) => {
    const stageDir = fs.mkdtempSync(path.join(os.tmpdir(), "mmbayes-bad-payload-"));
    fs.cpSync(distDir, stageDir, { recursive: true });
    fs.writeFileSync(
      path.join(stageDir, "dashboard_payloads.js"),
      'window.__MMBAYES_PAYLOADS__ = {"bracket":{"dashboard_schema_version":"9.0.0"},"technical":{"dashboard_schema_version":"9.0.0"}};',
    );

    await page.goto(`file://${path.join(stageDir, "index.html")}`, { waitUntil: "domcontentloaded" });
    await expect(page.getByRole("alert")).toContainText(/Failed to load dashboard payload/i);
    await expect(page.getByRole("heading", { name: /bracket dashboard/i })).toBeVisible();

    await page.goto(`file://${path.join(stageDir, "technical.html")}`, { waitUntil: "domcontentloaded" });
    await expect(page.getByRole("alert")).toContainText(/Failed to load dashboard payload/i);
    await expect(page.getByRole("heading", { name: /technical dashboard/i })).toBeVisible();
  });

  test("bracket builder opens filled, explains a game, and refills after a change", async ({ page }) => {
    const stageDir = stageApp();
    const errors = collectBrowserErrors(page);
    await page.setViewportSize({ width: 1440, height: 1000 });
    await page.goto(`file://${path.join(stageDir, "index.html")}`);
    await expect(page.locator(".bb-region .bb-game")).toHaveCount(60);
    const champion = page.locator(".bb-champion strong");
    const startChampion = await champion.innerText();
    await expect(page.getByRole("heading", { name: "Decisions worth a look" })).toBeVisible();

    await page.locator('[data-game="National|Championship|1"]').click();
    const panel = page.getByRole("complementary", { name: "Decision panel" });
    await expect(panel.getByRole("heading", { name: "Why" })).toBeVisible();
    const alternative = panel.locator(".bb-pick:not(.is-current)");
    await expect(panel.locator(".bb-delta", { hasText: "expected pts" })).toHaveCount(1);
    const newChampion = (await alternative.innerText()).replace("Pick ", "");
    await alternative.click();
    await expect(champion).toHaveText(newChampion);
    await expect(page.locator(".bb-team.is-yours")).not.toHaveCount(0);
    await page.getByRole("button", { name: "Undo" }).click();
    await expect(champion).toHaveText(startChampion);
    expect(errors).toEqual([]);
  });

  test("entries can be added, survive a reload, and keep distinct champions", async ({ page }) => {
    const stageDir = stageApp();
    await page.goto(`file://${path.join(stageDir, "index.html")}`);
    const tabs = page.getByRole("tab");
    const before = await tabs.count();
    await page.getByRole("button", { name: "+ Add entry" }).click();
    await expect(tabs).toHaveCount(before + 1);
    await page.reload();
    await expect(page.getByRole("tab")).toHaveCount(before + 1);
    const champions = (await page.getByRole("tab").allInnerTexts()).map((t) => t.split(": ")[1]);
    expect(new Set(champions).size).toBe(champions.length);
  });

  test("model views render their charts", async ({ page }) => {
    const stageDir = stageApp();
    await page.setViewportSize({ width: 1320, height: 960 });
    await page.goto(`file://${path.join(stageDir, "index.html")}`);
    await page.getByRole("button", { name: "How the model sees it" }).click();
    await expectSvgHasVisibleContent(page.getByRole("img", { name: /Win chance by rating gap/ }));
    await expectSvgHasVisibleContent(page.getByRole("img", { name: /Model Sweet 16 chance/ }));
    await expect(page.locator(".bb-heat tbody tr")).toHaveCount(24);
  });

  test("phone layout opens the decision panel as a closable drawer", async ({ page }) => {
    const stageDir = stageApp();
    await page.setViewportSize({ width: 390, height: 844 });
    await page.goto(`file://${path.join(stageDir, "index.html")}`);
    await page.locator(".bb-region .bb-game").nth(9).click();
    await expect(page.locator(".bb-panel-wrap.is-open")).toBeVisible();
    await page.getByRole("button", { name: "Close" }).click();
    await expect(page.locator(".bb-panel-wrap.is-open")).toHaveCount(0);
    await page.getByRole("button", { name: "Download picks" }).focus();
    await expect(page.getByRole("button", { name: "Download picks" })).toBeFocused();
  });
});
