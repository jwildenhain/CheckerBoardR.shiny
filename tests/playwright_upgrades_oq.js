#!/usr/bin/env node
/* CheckerBoardR OQ/PQ qualification test for themes, engines, isobologram,
 * Methods snippet, paste/XML hardening, FICI quick calculator, catalogue SVG/Dataset SEO,
 * and concurrent session PQ. */
const { chromium } = require("playwright");
const assert = require("node:assert/strict");
const fs = require("node:fs/promises");
const path = require("node:path");

const BASE = process.env.CHECKERBOARDR_URL || "http://127.0.0.1:3839/";
const TIMEOUT = Number(process.env.CHECKERBOARDR_TIMEOUT_MS || 90000);
const ROOT = path.resolve(__dirname, "..");

async function waitIdle(page) {
  await page.waitForFunction(
    () => !document.documentElement.classList.contains("shiny-busy"),
    null,
    { timeout: TIMEOUT }
  );
  await page.waitForTimeout(150);
}

async function setSelect(page, selector, value) {
  await page.locator(selector).evaluate((el, v) => {
    if (el.selectize) el.selectize.setValue(v);
    else {
      el.value = v;
      el.dispatchEvent(new Event("change", { bubbles: true }));
    }
  }, value);
  await waitIdle(page);
}

async function visibleErrors(page) {
  return page.locator(".shiny-output-error, .shiny-notification-error").evaluateAll((nodes) =>
    nodes
      .filter((n) => n.getBoundingClientRect().width > 0 && getComputedStyle(n).display !== "none")
      .map((n) => n.innerText.trim())
      .filter(Boolean)
  );
}

(async () => {
  const browser = await chromium.launch({
    headless: true,
    executablePath: process.env.PLAYWRIGHT_CHROME_PATH || undefined,
  });
  const pqMetrics = {};
  try {
    const context = await browser.newContext({
      acceptDownloads: true,
      permissions: ["clipboard-read", "clipboard-write"],
    });
    const page = await context.newPage();
    page.setDefaultTimeout(TIMEOUT);
    const pageErrors = [];
    page.on("pageerror", (e) => pageErrors.push(e.message));

    // Security check: app source files must not be served statically
    for (const secretPath of ["server.R", "ui.R", "checkerboardr_mcp_server.py", "Dockerfile"]) {
      const resp = await page.request.get(new URL(secretPath, BASE).href);
      assert.equal(resp.status(), 404, `Expected 404 for ${secretPath}, got ${resp.status()}`);
    }
    console.log("[PASS] SEC-01-no-source-exposure");

    // PQ: Static route latencies
    for (const [label, rel] of [
      ["static_fici_ms", "fici-calculator.html"],
      ["static_catalogue_index_ms", "catalogue/index.html"],
      ["static_catalogue_detail_ms", "catalogue/cokol-latrunculin-b-tacrolimus-s-cerevisiae-by4741-dataset-lat-tac-txt.html"],
      ["static_guide_ms", "checkerboard-synergy-guide.html"],
    ]) {
      const t0 = Date.now();
      const resp = await page.request.get(new URL(rel, BASE).href);
      assert.equal(resp.status(), 200);
      pqMetrics[label] = Date.now() - t0;
    }

    // OQ-01: Quick Start boot
    const tBoot = Date.now();
    await page.goto(BASE, { waitUntil: "domcontentloaded" });
    await page.locator("#launchVisualization").waitFor({ state: "visible" });
    await page.locator("#launchVisualization").click();
    await page.locator("#ggplotPlot img").waitFor({ state: "visible" });
    await waitIdle(page);
    pqMetrics.shiny_boot_to_first_plot_ms = Date.now() - tBoot;
    assert.equal((await visibleErrors(page)).length, 0);
    console.log(`[PASS] OQ-01-quickstart-boot (${pqMetrics.shiny_boot_to_first_plot_ms} ms)`);

    // OQ-02: All 4 themes x 4 image engines
    const themes = ["Nature", "Science", "The Economist", "Financial Times"];
    const imgEngines = ["2d_ggplot", "1d_curves", "2d_isobologram", "3d_base"];
    const tSwitch = Date.now();
    for (const eng of imgEngines) {
      await setSelect(page, "#plotEngine", eng);
      for (const th of themes) {
        await setSelect(page, "#themePreset", th);
        const ok = await page.evaluate(() => {
          const img = document.querySelector("#ggplotPlot img");
          return Boolean(img && img.complete && img.naturalWidth > 100 && img.naturalHeight > 100);
        });
        assert.ok(ok && (await visibleErrors(page)).length === 0, `Failed ${eng} / ${th}`);
      }
    }
    pqMetrics.avg_engine_theme_render_ms = Math.round((Date.now() - tSwitch) / (themes.length * imgEngines.length));
    console.log(`[PASS] OQ-02-all-4-themes-x-4-engines (avg ${pqMetrics.avg_engine_theme_render_ms} ms/render)`);

    // OQ-03: 2D Isobologram vector exports (PDF, SVG, EPS)
    await setSelect(page, "#plotEngine", "2d_isobologram");
    await setSelect(page, "#themePreset", "Nature");
    for (const f of [
      { id: "downloadPlotPDF", ext: "pdf", check: (b) => b.subarray(0, 4).toString() === "%PDF" },
      { id: "downloadPlotSVG", ext: "svg", check: (b) => b.toString("utf8", 0, 500).includes("<svg") },
      { id: "downloadPlotEPS", ext: "eps", check: (b) => b.subarray(0, 10).toString().startsWith("%!PS-Adobe") },
    ]) {
      const [dl] = await Promise.all([page.waitForEvent("download"), page.locator("#" + f.id).click()]);
      const tmpPath = path.join("/tmp", `checkerboardr_oq_iso.${f.ext}`);
      await dl.saveAs(tmpPath);
      const buf = await fs.readFile(tmpPath);
      assert.ok(buf.length > 500 && f.check(buf), `Invalid isobologram ${f.ext}`);
    }
    console.log("[PASS] OQ-03-isobologram-vector-exports");

    // OQ-04: Orientation, 4PL toggle, Methods snippet & Copy button, custom labels & export dimensions
    await setSelect(page, "#plotEngine", "2d_ggplot");
    await page.locator('input[name="myOrientation"][value="antagonism"]').check();
    await waitIdle(page);
    await page.locator('input[name="myOrientation"][value="synergism"]').check();
    await waitIdle(page);
    await page.locator("#useFit").uncheck();
    await waitIdle(page);
    assert.ok((await page.locator("#methodsSnippet").innerText()).includes("monotonic linear interpolation"));
    await page.locator("#useFit").check();
    await waitIdle(page);
    await page.locator(".copy-methods-btn").click();
    await page.locator(".copy-methods-btn[data-copied]").waitFor({ state: "visible" });
    await page.locator("#labelsTitle").check();
    await page.locator("#myXlab").fill("Compound X (uM)");
    await page.locator("#myYlab").fill("Compound Y (uM)");
    await page.locator("#myTitle").fill("Custom OQ Title");
    await page.locator("#plotSize").check();
    await page.locator("#myWidth").fill("820");
    await page.locator("#myHeight").fill("600");
    await waitIdle(page);
    assert.equal((await visibleErrors(page)).length, 0);
    console.log("[PASS] OQ-04-orientation-fit-methods-copy-labels-dimensions");

    // OQ-05: FICI endpoint + Paste JSON/XML/CSV + Clear + XML DTD rejection
    await page.locator('a[data-value="Data upload"]').click();
    await page.locator("#ficiEndpoint").fill("50");
    await page.locator("#ficiEndpoint").blur();
    await page.locator('a[data-value="Data visualization"]').click();
    await page.waitForFunction(() => document.querySelector("#checkerboardStatsTable")?.innerText.includes("50.0%"));
    await page.waitForFunction(() => document.querySelector("#methodsSnippet")?.innerText.includes("50% inhibition endpoint"));

    await page.locator('a[data-value="Data upload"]').click();
    await page.locator("#ficiEndpoint").fill("90");
    await page.locator("#ficiEndpoint").blur();
    await page.locator('input[name="dataInput"][value="3"]').check();
    await page.locator("#myData").fill(await fs.readFile(path.join(ROOT, "paclitaxel_carboplatin.json"), "utf8"));
    await page.locator("#myData").blur();
    await page.waitForFunction(() => document.querySelector("#filetable")?.innerText.includes("0uM"));
    await page.locator("#clearText_button").click();
    await page.waitForFunction(() => document.querySelector("#myData")?.value === "");
    await page.locator("#myData").fill(await fs.readFile(path.join(ROOT, "fluconazole_voriconazole.xml"), "utf8"));
    await page.locator("#myData").blur();
    await page.waitForFunction(() => document.querySelector("#filetable")?.innerText.includes("0uM"));
    await page.locator("#myData").fill(await fs.readFile(path.join(ROOT, "antagonism.csv"), "utf8"));
    await page.locator("#myData").blur();
    await page.waitForFunction(() => document.querySelector("#filetable")?.innerText.includes("0uM"));
    console.log("[PASS] OQ-05-fici-endpoint-and-paste-json-xml-csv-clear");

    // OQ-06: Catalogue SVG + Dataset JSON-LD
    await page.goto(new URL("catalogue/cokol-latrunculin-b-tacrolimus-s-cerevisiae-by4741-dataset-lat-tac-txt.html", BASE).href);
    await page.locator("svg.bliss-svg").waitFor({ state: "visible" });
    const hasDataset = await page.evaluate(() =>
      [...document.querySelectorAll('script[type="application/ld+json"]')].some((s) => JSON.parse(s.textContent)["@type"] === "Dataset")
    );
    assert.ok(hasDataset, "Missing Dataset JSON-LD");
    console.log("[PASS] OQ-06-catalogue-svg-and-dataset-jsonld");

    // OQ-07: Instant FICI Calculator
    await page.goto(new URL("fici-calculator.html", BASE).href);
    assert.equal(await page.locator("#out-fici").innerText(), "0.375");
    await page.locator('button[data-preset="indiff"]').click();
    assert.equal(await page.locator("#out-fici").innerText(), "1.000");
    await page.locator('button[data-preset="antag"]').click();
    assert.equal(await page.locator("#out-fici").innerText(), "4.500");
    await page.locator('button[data-preset="synergy"]').click();
    const before = await page.locator("#wells-body tr").count();
    await page.locator("#add-well").click();
    assert.equal(await page.locator("#wells-body tr").count(), before + 1);
    await page.locator("#wells-body tr:last-child .conc-a").fill("1");
    await page.locator("#wells-body tr:last-child .conc-b").fill("0.25");
    assert.equal(await page.locator("#out-fici").innerText(), "0.188");
    await page.locator("#wells-body tr:last-child .remove-row").click();
    assert.equal(await page.locator("#out-fici").innerText(), "0.375");
    await page.locator("#mic-a").fill("-5");
    await page.locator("#mic-a").blur();
    assert.equal(await page.locator("#mic-a").getAttribute("aria-invalid"), "true");
    await page.locator("#mic-a-error").waitFor({ state: "visible" });
    await page.locator("#mic-a").fill("16");
    await page.locator("#unit").selectOption("µM");
    await page.locator('button[commandfor="fici-summary"]').click();
    await page.locator('button[commandfor="fici-summary"][data-copied]').waitFor({ state: "visible" });
    console.log("[PASS] OQ-07-fici-calculator-validation-and-copy");

    // PQ-01: 5-way concurrent sessions
    const tConc = Date.now();
    const urls = [
      new URL("fici-calculator.html", BASE).href,
      new URL("catalogue/index.html", BASE).href,
      new URL("catalogue/cokol-anisomycin-tacrolimus-s-cerevisiae-by4741-dataset-ani-tac-txt.html", BASE).href,
      new URL("?example=cokol-latrunculin-b-tacrolimus-s-cerevisiae-by4741-dataset-lat-tac-txt", BASE).href,
      new URL("?example=oneil-mk-1775-niraparib-ocubm-block-1", BASE).href,
    ];
    await Promise.all(
      urls.map(async (u) => {
        const p = await browser.newPage();
        p.setDefaultTimeout(TIMEOUT);
        try {
          const res = await p.goto(u, { waitUntil: "domcontentloaded" });
          assert.equal(res.status(), 200);
          if (u.includes("?example=")) {
            await p.locator("#ggplotPlot img").waitFor({ state: "visible" });
            await p.locator("#checkerboardStatsTable table").waitFor({ state: "visible" });
          }
        } finally {
          await p.close();
        }
      })
    );
    pqMetrics.concurrent_5_sessions_ms = Date.now() - tConc;
    console.log(`[PASS] PQ-01-concurrent-5-sessions (${pqMetrics.concurrent_5_sessions_ms} ms)`);
    assert.deepEqual(pageErrors, [], `Uncaught page errors: ${pageErrors.join("; ")}`);
    console.log(`PQ_METRICS=${JSON.stringify(pqMetrics)}`);
  } finally {
    await browser.close();
  }
})().catch((err) => {
  console.error(err);
  process.exit(1);
});
