const { chromium } = require("playwright");
const assert = require("node:assert/strict");
const base = process.env.CHECKERBOARDR_URL || "http://127.0.0.1:3867/";
(async () => {
  const browser = await chromium.launch({executablePath: process.env.PLAYWRIGHT_CHROME_PATH || undefined});
  try {
    const page = await browser.newPage();
    page.setDefaultTimeout(75000);
    await page.goto(new URL("catalogue/index.html",base).href);
    assert.equal(await page.locator(".results tbody tr").count(),422);
    const headers = page.locator(".results thead button");
    assert.equal(await headers.count(),6);
    const checkOrder = async (column, dir) => {
      assert.equal(await page.locator("th[aria-sort]").count(), 1);
      assert.equal(await page.locator(".results th").nth(column).getAttribute("aria-sort"),dir);
      const cells = await page.locator(".results tbody tr:visible").evaluateAll((rows, i) =>
        rows.map(row => row.cells[i].dataset.value ?? row.cells[i].textContent.trim()), column);
      assert.ok(cells.length > 1);
      const collator = new Intl.Collator("en", {numeric:true, sensitivity:"base"});
      const sign = dir === "ascending" ? 1 : -1;
      for (let i = 1; i < cells.length; i++) {
        const [a,b] = [cells[i-1],cells[i]];
        if (!b) continue;
        assert.ok(a, "Missing calls should be last");
        assert.ok(sign * (column >= 4 ? Number(a) - Number(b) : collator.compare(a,b)) <= 0,
          "Wrong order for column " + column);
      }
    };
    await checkOrder(0,"ascending");
    for (let i = 0; i < 6; i++) {
      const button = headers.nth(i);
      const highFirst = i === 0 || i >= 4;
      await button.click();
      await checkOrder(i,highFirst ? "descending" : "ascending");
      await button.press("Enter");
      await checkOrder(i,highFirst ? "ascending" : "descending");
    }
    await page.locator("#study").selectOption({label:"Cokol et al. (2011)"});
    await page.reload();
    assert.equal(await page.locator(".results tbody tr:visible").count(),175);
    await checkOrder(5,"ascending");
    await page.locator("#study").selectOption("");
    await page.setViewportSize({width:390,height:844});
    assert.ok(await page.evaluate(() => document.documentElement.scrollWidth <= innerWidth));
    await headers.nth(5).click();
    await checkOrder(5,"descending");
    await page.setViewportSize({width:1280,height:900});
    console.log("PASS: six columns, numeric and text directions, keyboard, saved filter and sort, mobile");
    await page.locator("#search").fill("tacrolimus rapamycin");
    await page.locator("#paper").selectOption("Antagonism");
    assert.equal(await page.locator(".results tr:visible td:first-child a").count(),1);
    const smoothness = await page.locator(".results tr:visible td.smoothness").innerText();
    await page.locator(".results tr:visible td:first-child a").click();
    await page.getByText("Surface smoothness " + smoothness + " / 100", {exact:true}).waitFor();
    assert.equal(await page.locator("#largest-reversal").count(),1);
    await page.getByText("Published interaction", {exact:true}).waitFor();
    const source = await page.getByRole("link",{name:"Download matrix CSV"}).getAttribute("href");
    const csv = await page.request.get(new URL(source,page.url()).href);
    assert.ok(csv.ok());
    const sourceCsv = await csv.text();
    const original = Number(sourceCsv.split("\n").at(-2).split(",").at(-1));
    await page.getByRole("link",{name:"Open in CheckerBoardR"}).click();
    const cell = page.locator("#published-editor tbody tr:last-child input:last-of-type").last();
    const heatmap = page.locator("#ggplotPlot img");
    await page.locator("#publishedEditor summary").click();
    assert.equal(Number(await cell.inputValue()), original);
    await heatmap.waitFor();
    await page.waitForFunction(() => !document.documentElement.classList.contains("shiny-busy"));
    const old = await heatmap.getAttribute("src");
    await cell.fill("0.123456");
    await page.locator("#apply-published").click();
    await page.getByText("Session edits applied", {exact:true}).waitFor();
    await page.waitForFunction(src => document.querySelector("#ggplotPlot img")?.src && document.querySelector("#ggplotPlot img").getAttribute("src") !== src,old);
    await page.locator("#publishedEditor summary").click();
    assert.equal(Number(await cell.inputValue()),0.123456);
    const download = await page.request.get(await page.locator("#downloadPublished").getAttribute("href").then(h=>new URL(h,page.url()).href));
    assert.ok((await download.text()).includes("0.123456"));
    await page.locator("#resetPublished").click();
    await page.getByText("Published measurements", {exact:true}).waitFor();
    await page.locator("#publishedEditor summary").click();
    assert.equal(Number(await cell.inputValue()),original);
    await page.goto(new URL("?example=oneil-mk-1775-niraparib-ocubm-block-1",base).href);
    await page.getByRole("heading",{name:/MK-1775 × Niraparib/}).waitFor();
    await page.locator("#ggplotPlot img").waitFor();
    await page.locator("#checkerboardStatsTable table").waitFor();
    assert.equal(await page.locator(".shiny-output-error:visible").count(),0);
    await page.goto(new URL("catalogue/index.html?search=chemgrid&sort=surface&dir=desc",base).href);
    const archive = page.locator(".results tbody tr:visible");
    assert.equal(await archive.count(),26);
    assert.match(await archive.first().innerText(),/SEW02826 × Butamben/);
    assert.equal(await archive.locator("td:nth-child(5)[data-value='']").count(),26);
    await archive.first().locator("a").click();
    assert.equal(await page.locator(".plate td").count(),64);
    await page.getByRole("link",{name:"Open in CheckerBoardR"}).click();
    const valueAt = (type, z) => page.waitForFunction(([type,z])=>{
      const trace=document.querySelector("#growthPlot")?.data?.[0];
      return trace?.type === type && trace.z[0][0] === z && trace.z[0][1] === 0.6402 &&
        trace.z[1][0] === 0.6316 && trace.z[7][7] === 0.0402;
    },[type,z]);
    await valueAt("heatmap",0.6244);
    assert.equal(await page.locator("#downloadMatrixCSV:visible, #checkerboardStatsTable:visible, #synergyModel:visible").count(),0);
    await page.locator("#publishedEditor summary").click();
    await page.locator("#published-editor input").first().fill("0.8123");
    await page.locator("#apply-published").click();
    await valueAt("heatmap",0.8123);
    await page.locator("#growthView input[value=surface]").check();
    await valueAt("surface",0.8123);
    await page.locator("#publishedEditor summary").click();
    await page.locator("#resetPublished").click();
    await valueAt("surface",0.6244);
    assert.equal(await page.locator(".shiny-output-error:visible").count(),0);
    console.log("PASS: 26 growth-only pairs, original row/column order, edits, surface, reset and model isolation");
    console.log("PASS: 422 entries, search and published-call filter, source CSV, viability and inhibition launches, changed heatmap, session CSV and restore");
  } finally { await browser.close(); }
})().catch(e=>{console.error(e);process.exit(1);});
