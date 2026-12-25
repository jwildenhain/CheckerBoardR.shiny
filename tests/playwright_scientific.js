const { chromium } = require("playwright");
const assert = require("node:assert/strict");
const fs = require("node:fs/promises");
const base = process.env.CHECKERBOARDR_URL || "http://127.0.0.1:3867/";

(async () => {
  const browser = await chromium.launch({ executablePath: process.env.PLAYWRIGHT_CHROME_PATH || undefined });
  const page = await browser.newPage({ viewport: { width: 1400, height: 1000 },
    permissions: ["clipboard-read", "clipboard-write"] });
  const doi = "https://doi.org/10.1038/sdata.2016.95";
  const checkCitation = async id => {
    const reference = page.locator("#" + id);
    await reference.waitFor({ state: "visible" });
    assert.equal(await reference.locator("a").getAttribute("href"), doi);
    const text = await reference.innerText();
    assert.match(text, /Wildenhain J et al.*Scientific Data 3, 160095 \(2016\)/);
    const button = page.locator('button[commandfor="' + id + '"]');
    await button.click();
    await page.locator('button[commandfor="' + id + '"][data-copied]').waitFor();
    assert.equal(await page.evaluate(() => navigator.clipboard.readText()), text.trim());
  };
  page.setDefaultTimeout(60000);
  const select = (id, value) => page.locator("#" + id).evaluate((el, val) => el.selectize.setValue(val), value);
  const tab = name => page.locator('a[data-value="' + name + '"]').click();
  const methods = text => page.waitForFunction(t => document.querySelector("#methodsSnippet")?.innerText.includes(t), text);
  const idle = () => page.waitForFunction(() => !document.documentElement.classList.contains("shiny-busy"));
  const plot = page.locator("#ggplotPlot img");
  const download = async id => {
    const [file] = await Promise.all([
      page.waitForEvent("download"),
      page.locator("#" + id).click(),
    ]);
    assert.equal(await file.failure(), null);
    return fs.readFile(await file.path(), "utf8");
  };
  try {
    await page.goto(base);
    await checkCitation("aboutCitation");
    await tab("News");
    await page.getByRole("heading", {name:"Corrected Loewe scores and dose labels"}).waitFor();
    await page.getByRole("heading", {name:"Model comparison, vector figures and reports"}).waitFor();
    assert.equal(await page.getByText("illustrated report guide").getAttribute("href"),
      "https://github.com/jwildenhain/CheckerBoardR.shiny/wiki/Comparison-and-reports");
    const notice = page.locator('a[href$="/wiki/News-and-FAQ"]:visible');
    assert.equal(await notice.getAttribute("href"), "https://github.com/jwildenhain/CheckerBoardR.shiny/wiki/News-and-FAQ");
    await tab("FAQ");
    const faq = await page.locator(".tab-pane.active").innerText();
    for (const term of ["Opposite corner", "replicates and applied edits", "replay_report.R", "Loewe_limited", "Consensus", "1e-5uM", "calculate_synergy_from_csv",
      "isobologram", "Synergy score", "bootstrap interval", "<drug_combination>"]) {
      assert.ok(faq.includes(term), "FAQ is missing " + term);
    }
    console.log("PASS: News, correction notice link and FAQ");
    await tab("Data upload");
    await page.locator("#filetable table").waitFor();
    await page.locator('input[name=dataInput][value="3"]').check();
    const paste = async (input, label) => {
      await page.locator("#myData").fill(input);
      await page.locator("#myData").dispatchEvent("change");
      await page.waitForFunction(t => document.querySelector("#filetable")?.innerText.includes(t), label);
    };
    await paste(await fs.readFile("antagonism.csv", "utf8"), "16uM");
    assert.equal(await page.locator("#filetable tbody tr").count(), 8);
    await paste(",0nM,1e-05nM,1e3nM\n0nM,1,.8,.6\n1nM,.9,.7,.3", "1e-05nM");
    await tab("Data visualization");
    await plot.waitFor();
    await methods("Bliss Score");
    await methods(doi);
    await checkCitation("resultsCitation");
    console.log("PASS: ChemGRID citation, both clipboard buttons and methods DOI");
    await idle();
    const tiny = await download("downloadMatrixCSV");
    assert.ok(tiny.includes("1e-05nM") && tiny.includes("1e3nM"));
    console.log("PASS: labelled CSV paste and scientific-notation CSV export");

    await tab("Data upload");
    const doses = [0, .25, .5, 1, 2, 4];
    const input = ["conc,"+doses.join(","), ...doses.map(b =>
      [b, ...doses.map(a => 1 / (1 + a + b))].join(","))].join("\n");
    await paste(input, "0.25");
    await tab("Data visualization");
    await select("synergyModel","Loewe");
    await methods("Loewe Score");
    await idle();
    const [header, ...rows] = (await download("downloadMatrixCSV")).trim().replaceAll('"','').split(/\r?\n/);
    const columns = header.split(",");
    const idx = columns.indexOf("Loewe_score");
    assert.ok(idx >= 0 && columns.includes("Loewe_limited"));
    assert.equal(rows.length,36);
    const error = Math.max(...rows.map(row => Math.abs(Number(row.split(",")[idx]))));
    assert.ok(error < .001, "Maximum absolute Loewe error " + error);
    console.log("PASS: all 36 additive-grid scores. Maximum absolute error",error);
    for (const [value,title] of [["reference","Loewe Reference Effect"],["observed","Adjusted Inhibition"],["score","Loewe Score"]]) {
      await select("plotValue",value);
      await methods(title);
    }
    await idle();
    const old = await plot.getAttribute("src");
    await page.locator("#flipDataZ").check();
    await page.waitForFunction(src => document.querySelector("#ggplotPlot img")?.getAttribute("src") !== src, old);
    await idle();
    assert.equal(await download("downloadMatrixCSV").then(csv => csv.trim().replaceAll('"','').split(/\r?\n/).slice(1).join("\n")), rows.join("\n"));
    await select("plotEngine","3d_plotly");
    await page.waitForFunction(() => document.querySelector("#plotlyPlot")?.layout?.scene?.zaxis?.autorange === "reversed");
    await select("plotEngine","2d_isobologram");
    await plot.waitFor();
    await idle();
    assert.ok((await download("downloadPlotSVG")).includes("<svg"));
    assert.equal(await page.locator(".shiny-output-error:visible, .shiny-notification-error:visible").count(),0);
    console.log("PASS: methods metric changes, unchanged signed export, reversed Plotly axis, isobologram SVG");
  } catch (error) {
    console.error(await page.locator("#methodsSnippet, .shiny-output-error:visible").allInnerTexts());
    throw error;
  } finally {
    await browser.close();
  }
})().catch(error => {console.error(error); process.exitCode = 1;});
