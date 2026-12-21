const { test, expect } = require("@playwright/test");
const fs = require("node:fs");
const os = require("node:os");
const path = require("node:path");

const repoRoot = path.resolve(__dirname, "..");
const distDir = path.join(repoRoot, "frontend", "dist");

/**
 * Add a played Opening Round and first round to a bracket payload: the first
 * team listed in each game wins.
 */
function withFirstRoundResults(bracketJson) {
  const payload = JSON.parse(bracketJson);
  const builder = payload.builder;
  const known = new Map();
  for (const row of builder.play_in_winners ?? []) {
    known.set(row.teamA, row.winner);
    known.set(row.teamB, row.winner);
  }
  const results = [];
  for (const slots of Object.values(builder.regions)) {
    const teams = slots.map((slot) => {
      if (!Array.isArray(slot) || slot.length === 1) return Array.isArray(slot) ? slot[0] : slot;
      const winner = known.get(slot[0]) ?? slot[0];
      results.push({ round: "First Four", teamA: slot[0], teamB: slot[1], winner });
      return winner;
    });
    for (let i = 0; i < teams.length; i += 2) {
      results.push({ round: "Round of 64", teamA: teams[i], teamB: teams[i + 1], winner: teams[i] });
    }
  }
  builder.results = results;
  return JSON.stringify(payload);
}

function stageApp({ results = false, seasonScores = false, championshipScores = false, entrySets = false } = {}) {
  const stageDir = fs.mkdtempSync(path.join(os.tmpdir(), "mmbayes-frontend-e2e-"));
  fs.cpSync(distDir, stageDir, { recursive: true });
  const fixture = fs.readFileSync(
    path.join(repoRoot, "tests", "fixtures", "dashboard_payload_bracket.json"),
    "utf8",
  );
  let bracket = results ? withFirstRoundResults(fixture) : fixture;
  if (championshipScores) {
    const payload = JSON.parse(bracket);
    for (const pair of payload.builder.title_tiebreakers) {
      Object.assign(pair, { winner_score: 79, runner_up_score: 69, tiebreaker: 148 });
    }
    bracket = JSON.stringify(payload);
  }
  if (seasonScores) {
    const payload = JSON.parse(bracket);
    const [first, second] = payload.builder.entries;
    payload.builder.season_scores = {
      run_id: "frozen_fixture", played: 32, complete: false,
      entries: [
        { id: first.id, champion: first.champion, points: 24, correct: 24, tiebreaker: 146, points_vs_favorites: 1 },
        { id: second.id, champion: second.champion, points: 22, correct: 22, tiebreaker: 151, points_vs_favorites: -1 },
      ],
      favorites: { champion: first.champion, points: 23, correct: 23 },
    };
    bracket = JSON.stringify(payload);
  }
  if (entrySets) {
    const payload = JSON.parse(bracket);
    payload.builder.entry_sets = JSON.parse(
      fs.readFileSync(path.join(repoRoot, "tests", "fixtures", "entry_sets.json"), "utf8"),
    ).entry_sets;
    bracket = JSON.stringify(payload);
  }
  const technical = fs.readFileSync(
    path.join(repoRoot, "tests", "fixtures", "dashboard_payload_technical.json"),
    "utf8",
  );
  const technicalPayload = JSON.parse(technical);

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

  test("technical page shows the model comparison, calibration and backtest", async ({ page }) => {
    const errors = collectBrowserErrors(page);
    await page.setViewportSize({ width: 1320, height: 960 });
    const stageDir = stageApp();
    await page.goto(`file://${path.join(stageDir, "technical.html")}`, { waitUntil: "domcontentloaded" });
    await expect(page.getByRole("heading", { name: /model evidence/ })).toBeVisible();
    const comparison = page.getByRole("region", { name: "Which winner model" });
    await expect(comparison.locator("tbody tr")).toHaveCount(5);
    await expect(comparison.getByText(/at commit fixture/)).toBeVisible();
    await expectSvgHasVisibleContent(page.getByRole("img", { name: "Predicted against observed win rate" }));
    await expect(page.getByRole("region", { name: "Backtest by tournament" }).locator("tbody tr")).toHaveCount(3);
    await page.getByRole("link", { name: "Bracket" }).click();
    await expect(page.locator(".bb-region .bb-game")).toHaveCount(60);
    expect(errors).toEqual([]);
  });

  test("results open to the frozen scores and keep drafts separate", async ({ page }) => {
    const stageDir = stageApp({ results: true, seasonScores: true });
    const errors = collectBrowserErrors(page);
    await page.setViewportSize({ width: 390, height: 844 });
    await page.goto(`file://${path.join(stageDir, "index.html")}`);
    const delivered = page.getByRole("region", { name: "How the delivered brackets scored" });
    await expect(delivered.getByRole("row", { name: /Entry 1/ })).toContainText("24 of 32");
    await expect(delivered.getByRole("row", { name: /Entry 2/ })).toContainText("-1");
    await expect(delivered.getByRole("row", { name: /Favorites baseline/ })).toContainText("23 of 32");
    await expect(page.getByRole("region", { name: "Your draft and recorded submission scores" })).toBeVisible();
    expect(await delivered.getByRole("table").evaluate((table) =>
      table.getBoundingClientRect().right <= window.innerWidth,
    )).toBe(true);
    expect(errors).toEqual([]);
  });

  test("shows copy-ready championship scores and retains them in a recorded entry", async ({ page }) => {
    const stageDir = stageApp({ championshipScores: true });
    await page.setViewportSize({ width: 390, height: 844 });
    await page.goto(`file://${path.join(stageDir, "index.html")}`);
    const group = page.getByRole("group", { name: "ESPN championship tiebreaker" });
    const champion = await page.locator(".bb-champion strong").innerText();
    await expect(group.getByText(`${champion} 79`, { exact: true })).toBeVisible();
    await expect(group.getByText(/ 69$/)).toBeVisible();
    expect(await group.evaluate((element) => element.getBoundingClientRect().right <= innerWidth)).toBe(true);
    await page.getByRole("button", { name: "Record submitted picks" }).click();
    await page.reload();
    const received = page.waitForEvent("download");
    await page.getByRole("button", { name: "Download submitted picks" }).click();
    const csv = fs.readFileSync(await (await received).path(), "utf8");
    expect(csv).toContain(`"championship_winner_score","","","${champion}","","79"`);
    expect(csv).toMatch(/"championship_runner_up_score","","","[^"]+","","69"/);
    expect(csv).toContain('"tiebreaker","","","","","148"');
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
    await expect(page.getByRole("heading", { name: /model evidence/ })).toBeVisible();
    await expect(page.getByRole("region", { name: "Which winner model" }).locator("tbody tr")).not.toHaveCount(0);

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
    // The two road charts share one legend naming every team they draw.
    const road = page.locator("section", { has: page.locator("#road") });
    await expect(road.getByRole("list", { name: "Teams in both charts" }).locator("li")).toHaveCount(4);
  });

  test("results tab stays hidden before tip-off", async ({ page }) => {
    const stageDir = stageApp();
    await page.goto(`file://${path.join(stageDir, "index.html")}`);
    await expect(page.locator(".bb-region .bb-game")).toHaveCount(60);
    await expect(page.getByRole("button", { name: "Results" })).toHaveCount(0);
  });

  test("results tab scores entries and plays out the bracket mid-tournament", async ({ page }) => {
    const stageDir = stageApp({ results: true });
    const errors = collectBrowserErrors(page);
    await page.setViewportSize({ width: 1320, height: 960 });
    await page.goto(`file://${path.join(stageDir, "index.html")}`);
    await page.getByRole("button", { name: "Results" }).click();
    await expect(page.getByText("32 of 63 main-bracket games are played.")).toBeVisible();
    const rows = page.locator(".bb-results tbody tr");
    await expect(rows).toHaveCount(await page.getByRole("tab").count());
    await expect(page.locator(".bb-results thead th", { hasText: "Max possible" })).toBeVisible();
    const firstRoundHits = await page.locator(".bb-team.is-hit").count();
    const firstRoundMisses = await page.locator(".bb-team.is-miss").count();
    expect(firstRoundHits + firstRoundMisses).toBe(32 + (await page.locator(".bb-playins .bb-team.is-hit, .bb-playins .bb-team.is-miss").count()));
    await expect(page.locator(".bb-team.is-pending")).toHaveCount(31);
    const points = Number(await rows.first().locator("td").nth(1).innerText());
    expect(points).toBe(await page.locator(".bb-region .bb-team.is-hit").count());
    const chart = page.getByRole("img", { name: /Expected and actual favorite wins/ });
    await expectElementBox(chart, 200, 60);
    const bins = await chart.locator(".bb-range").count();
    expect(bins).toBeGreaterThan(0);
    await expect(chart.locator("circle.bb-dot")).toHaveCount(bins);
    expect(errors).toEqual([]);
  });

  test("no view is wider than a phone screen", async ({ page }) => {
    const stageDir = stageApp({ results: true });
    await page.setViewportSize({ width: 390, height: 844 });
    await page.goto(`file://${path.join(stageDir, "index.html")}`);
    const pageWidth = () => page.evaluate(() => document.documentElement.scrollWidth);
    expect(await pageWidth()).toBeLessThanOrEqual(390);
    for (const view of ["How the model sees it", "Results"]) {
      await page.getByRole("button", { name: view }).click();
      expect(await pageWidth()).toBeLessThanOrEqual(390);
    }
  });

  test("keyboard users reach a game's evidence and can close the drawer with Escape", async ({ page }) => {
    const stageDir = stageApp();
    await page.setViewportSize({ width: 1320, height: 960 });
    await page.goto(`file://${path.join(stageDir, "index.html")}`);
    const game = page.locator('[data-game="National|Championship|1"]');
    await game.focus();
    await page.keyboard.press("Enter");
    const panel = page.getByRole("complementary", { name: "Decision panel" });
    await expect(panel.getByRole("heading", { level: 2 })).toBeFocused();
    await page.keyboard.press("Tab");
    expect(await panel.evaluate((el) => el.contains(document.activeElement))).toBe(true);
    await panel.getByRole("button", { name: "← All decisions" }).click();
    await expect(panel.getByRole("heading", { name: "Decisions worth a look" })).toBeFocused();

    await page.setViewportSize({ width: 390, height: 844 });
    await game.focus();
    await page.keyboard.press("Enter");
    await expect(page.locator(".bb-panel-wrap.is-open")).toBeVisible();
    await page.keyboard.press("Escape");
    await expect(page.locator(".bb-panel-wrap.is-open")).toHaveCount(0);
    await expect(game).toBeFocused();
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

test("ESPN guide is read-only, preserves both sides and filters only entry disagreements", async ({ page }) => {
  const dir = stageApp({ championshipScores: true });
  await page.setViewportSize({ width: 390, height: 844 });
  await page.goto("file://" + path.join(dir, "index.html"));
  const button = name => page.getByRole("button", { name, exact: true });
  const entries = page.getByRole("tab");
  const originals = [];
  for (let i = 0; i < 2; i++) {
    await entries.nth(i).click();
    originals.push(await page.locator(".bb-game").evaluateAll(cards =>
      Object.fromEntries(cards.filter(c => !c.dataset.game.includes("|slot|")).map(c => [
        c.dataset.game, [...c.querySelectorAll(".bb-team")].map(t => [
          t.querySelector(".bb-seed").textContent, t.querySelector(".bb-name").lastChild.textContent, t.classList.contains("is-pick")
        ])
      ]))
    ));
  }
  await button("Enter on ESPN").click();
  const guide = page.locator(".bb-guide");
  await expect(guide.locator("input")).toHaveCount(0);
  await expect(button("Record submitted picks")).toBeHidden();
  await expect(button("+ Add entry")).toBeHidden();
  await expect(guide).not.toContainText("copied");
  for (let i = 0; i < 2; i++) {
    await entries.nth(i).click();
    const champion = (await entries.nth(i).innerText()).split(": ")[1];
    await expect(guide.locator(".bb-guide-score")).toContainText(champion + " 79");
    const displayed = await guide.locator("[data-game]").evaluateAll(cards =>
      Object.fromEntries(cards.map(c => [c.dataset.game, [...c.querySelectorAll(".bb-team")].map(t => [
        t.querySelector(".bb-seed").textContent, t.querySelector(".bb-name").textContent, t.classList.contains("is-pick")
      ])]))
    );
    expect(Object.keys(displayed)).toHaveLength(63);
    expect(displayed).toEqual(originals[i]);
    expect(await guide.locator(".bb-name").evaluateAll(names =>
      names.every(n => n.scrollWidth <= n.clientWidth && n.scrollHeight <= n.clientHeight)
    )).toBe(true);
  }
  const different = Object.keys(originals[0]).filter(id =>
    originals[0][id].find(t => t[2])[1] !== originals[1][id].find(t => t[2])[1]);
  await button("Differences only").click();
  const ids = await guide.locator("[data-game]").evaluateAll(rows => rows.map(r => r.dataset.game));
  expect(ids.sort()).toEqual(different.sort());
  await entries.first().click();
  await expect(guide.locator("[data-game]")).toHaveCount(different.length);
  expect(await page.evaluate(() => localStorage.length)).toBe(0);
  expect(await page.evaluate(() => document.documentElement.scrollWidth)).toBeLessThanOrEqual(390);
});

test("a failed draft save keeps both complete exports available", async ({ page }) => {
  const dir = stageApp({ championshipScores: true });
  await page.goto("file://" + path.join(dir, "index.html"));
  const button = name => page.getByRole("button", { name, exact: true });
  const csv = async name => {
    const received = page.waitForEvent("download");
    await button(name).click();
    const lines = fs.readFileSync(await (await received).path(), "utf8").split("\n");
    expect(lines).toHaveLength(67);
    return lines;
  };
  const original = await csv("Download picks");
  await button("Record submitted picks").click();
  await expect(button("Submitted picks recorded")).toBeVisible();
  await page.evaluate(() => {
    Storage.prototype.setItem = () => { throw new DOMException("quota","QuotaExceededError"); };
  });
  await page.locator('[data-game="National|Championship|1"]').click();
  await page.locator(".bb-pick:not(.is-current)").click();
  await expect(page.getByRole("alert")).toBeVisible();
  expect(await csv("Download submitted picks")).toEqual(original);
  const champion = await page.locator(".bb-champion strong").innerText();
  await expect(button("Download draft picks")).toHaveCount(1);
  const draft = await csv("Download draft picks");
  expect(draft.at(-4)).toMatch(new RegExp('"' + champion + '"$'));
  expect(draft.at(-3)).toContain('"' + champion + '","","79"');
  expect(draft.at(-3)).not.toEqual(original.at(-3));
});

test("two tabs contend for one save without replacing the winning record", async ({page,context})=>{
  const dir = stageApp({championshipScores:true});
  const other = await context.newPage();
  const url = "file://" + path.join(dir,"index.html");
  await page.goto(url);
  await other.goto(url);
  await other.getByRole("tab").nth(1).click();
  const year = await page.evaluate(()=>window.__MMBAYES_PAYLOADS__.bracket.builder.year);
  const key = "mmbayes-entries-"+year;
  await page.evaluate(k=>new Promise(ready=>{
    navigator.locks.request(k,()=>new Promise(release=>{window.finishLock=release;ready();}));
  }),key);
  await Promise.all([page,other].map(tab=>tab.getByText("Record submitted picks").click()));
  expect(await page.evaluate(k=>localStorage.getItem(k),key)).toBeNull();
  await page.evaluate(()=>window.finishLock());
  await expect.poll(async()=> (await page.getByRole("alert").count())+(await other.getByRole("alert").count())).toBe(1);
  const saved = await page.evaluate(k=>JSON.parse(localStorage.getItem(k)),key);
  expect(saved.filter(e=>e.submittedPicks)).toHaveLength(1);
  const losing = await page.getByRole("alert").count() ? page : other;
  await losing.reload();
  losing.once("dialog", dialog => dialog.accept());
  await losing.getByRole("button",{name:"Use saved brackets"}).click();
  await expect(losing.getByRole("alert")).toHaveCount(0);
  expect(await losing.evaluate(k=>sessionStorage.getItem(k),key)).toBeNull();
  expect(await losing.evaluate(k=>JSON.parse(localStorage.getItem(k)),key)).toEqual(saved);
});

test("reloading before the storage lock opens recovers a pending submission", async ({ page, context })=>{
  const url="file://"+path.join(stageApp({championshipScores:true}),"index.html");
  const blocker=await context.newPage();
  await blocker.goto(url);
  await page.goto(url);
  await blocker.evaluate(()=>new Promise(ready=>{
    const key="mmbayes-entries-"+window.__MMBAYES_PAYLOADS__.bracket.builder.year;
    navigator.locks.request(key,()=>new Promise(release=>{window.releaseLock=release;ready();}));
  }));
  await page.getByText("Record submitted picks").click();
  await expect(page.getByText("Saving…")).toBeVisible();
  await page.reload();
  await blocker.evaluate(()=>window.releaseLock());
  await expect(page.getByText("Submitted picks recorded")).toBeVisible();
  await page.reload();
  await expect(page.getByText("Download submitted picks")).toBeVisible();
});

test("bracket and played results show whole team names beside their probabilities", async ({ page }) => {
  const dir = stageApp({ results: true });
  await page.goto("file://" + path.join(dir, "index.html"));
  for (const view of ["Bracket", "Results"]) {
    await page.getByRole("button", { name: view, exact: true }).click();
    const board = page.locator(".bb-board");
    await expect(board.locator(".bb-region .bb-name")).toHaveCount(120);
    await expect(board.locator(".bb-national .bb-name")).toHaveCount(6);
    expect(await board.locator(".bb-playins .bb-name").count()).toBeGreaterThan(0);
    for (const width of [320, 375, 390, 430, 768, 981, 1440]) {
      await page.setViewportSize({ width, height: 844 });
      const defects = await board.evaluate((root) => {
        const errors = [];
        for (const name of root.querySelectorAll(".bb-name")) {
          const box = name.getBoundingClientRect();
          const probability = name.nextElementSibling.getBoundingClientRect();
          const card = name.closest(".bb-game").getBoundingClientRect();
          if (!box.width || name.scrollWidth > name.clientWidth + 1 ||
              name.scrollHeight > name.clientHeight + 1 || box.right > probability.left ||
              box.left < 0 || probability.right > innerWidth || probability.right > card.right ||
              box.top < card.top || box.bottom > card.bottom) {
            errors.push(name.textContent);
          }
        }
        for (const group of root.querySelectorAll(".bb-rounds")) {
          // Check cards, excluding the decorative dot that overhangs the right edge.
          const bounds = group.getBoundingClientRect();
          for (const card of group.querySelectorAll(".bb-game")) {
            const box = card.getBoundingClientRect();
            if (box.left < bounds.left - 1 || box.right > bounds.right + 1) errors.push("scrolling rounds");
          }
        }
        return errors;
      });
      expect(defects, view + " at " + width).toEqual([]);
    }
    await board.locator(".bb-name").first().evaluate((name) => {
      name.lastChild.textContent = "Saint Francis University of Pennsylvania (VeryLongUnbrokenCampusName)";
    });
    await page.setViewportSize({ width: 320, height: 700 });
    const longName = board.locator(".bb-name").first();
    expect(await longName.evaluate((el) =>
      el.scrollWidth <= el.clientWidth + 1 && el.scrollHeight <= el.clientHeight + 1 &&
      el.getBoundingClientRect().height > 25 && el.nextElementSibling.getBoundingClientRect().right <= innerWidth
    )).toBe(true);
  }

});

test("the number typed in the app chooses that many distinct brackets and survives a reload", async ({ page }) => {
  const stageDir = stageApp({ entrySets: true });
  const errors = collectBrowserErrors(page);
  for (const viewport of [{ width: 1320, height: 960 }, { width: 390, height: 844 }]) {
    await page.setViewportSize(viewport);
    await page.goto(`file://${path.join(stageDir, "index.html")}`);
    await page.evaluate(() => localStorage.clear());
    await page.reload();
    const field = page.getByLabel("Brackets to enter");
    await expect(field).toHaveValue("2");
    await field.fill("many");
    await page.getByRole("button", { name: /^Show/ }).click();
    await expect(page.getByRole("alert")).toContainText("whole number");
    await field.fill("9");
    await page.getByRole("button", { name: /^Show/ }).click();
    await expect(page.getByText(/Showing 9 brackets/)).toBeVisible();
    await expect(page.getByRole("tab")).toHaveCount(9);
    const key = await page.evaluate(() => Object.keys(localStorage).find((k) => k.startsWith("mmbayes-entries-")));
    const saved = await page.evaluate((k) => JSON.parse(localStorage.getItem(k)), key);
    expect(new Set(saved.map((entry) => JSON.stringify(entry.startPicks))).size).toBe(9);
    expect(await page.locator(".bb-count").evaluate((el) => el.getBoundingClientRect().right <= innerWidth)).toBe(true);
    await page.screenshot({ path: path.join(stageDir, `count-${viewport.width}.png`) });
    await page.reload();
    await expect(page.getByRole("tab")).toHaveCount(9);
    await page.getByRole("tab").nth(8).click();
    const received = page.waitForEvent("download");
    await page.getByRole("button", { name: "Download picks" }).click();
    const csv = fs.readFileSync(await (await received).path(), "utf8");
    expect(csv.split("\n").length).toBeGreaterThan(60);
  }
  console.log("screenshots in " + stageDir);
  expect(errors).toEqual([]);
});
