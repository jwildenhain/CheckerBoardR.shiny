const {chromium} = require("playwright");
const assert = require("node:assert/strict");
const fs = require("node:fs/promises");
const path = require("node:path");
const {pathToFileURL} = require("node:url");
const {execFileSync} = require("node:child_process");
const base = process.env.CHECKERBOARDR_URL || "http://127.0.0.1:3867/";
const out = path.resolve("test-results/comparison");

(async () => {
  await fs.mkdir(out, {recursive:true});
  const browser = await chromium.launch({executablePath:process.env.PLAYWRIGHT_CHROME_PATH || undefined});
  const page = await browser.newPage({viewport:{width:1440,height:1024}});
  const errors = [];
  page.on("pageerror", error => errors.push(error.message));
  page.setDefaultTimeout(30000);
  const tab = name => page.locator('a[data-value="' + name + '"]').click();
  const compare = async () => {
    await tab("Compare models");
    await page.locator("#comparisonSummary tbody tr").first().waitFor();
    await page.locator("#downloadReport[href]:visible").waitFor();
    await page.waitForFunction(() => document.querySelector("#figurePreview img")?.naturalWidth > 0);
  };
  const save = async id => {
    const [download] = await Promise.all([page.waitForEvent("download"), page.locator("#"+id).click()]);
    const file = path.join(out, download.suggestedFilename());
    assert.equal(await download.failure(), null);
    await download.saveAs(file);
    return file;
  };
  const checkReport = async () => {
    const file = await save("downloadReport");
    const report = await browser.newPage();
    await report.goto(pathToFileURL(file).href);
    assert.equal(await report.locator("script").count(), 0);
    assert.equal(await report.locator("img").count(), 6);
    assert.ok(await report.locator("img").evaluateAll(imgs =>
      imgs.every(img => img.src.startsWith("data:image/") && img.complete && img.naturalWidth > 0)));
    for (const id of ["scores", "responses"]) {
      const panel = report.locator("#"+id);
      assert.ok(await panel.locator(".front").isVisible());
      assert.ok(await panel.locator(".back").isHidden());
      await panel.locator(".rotate").check();
      assert.ok(await panel.locator(".front").isHidden());
      assert.ok(await panel.locator(".back").isVisible());
      assert.notEqual(await panel.locator(".front").getAttribute("src"), await panel.locator(".back").getAttribute("src"));
    }
    assert.equal(await report.locator(".agent-cards strong").count(),2);
    await report.locator("#single-doses summary").click();
    const input = JSON.parse(await report.locator("#analysis-input").textContent());
    assert.equal(await report.locator("#single-doses tbody tr").count(), input.rows.length + input.columns.length);
    assert.ok((await report.locator("#scores .front").getAttribute("alt")).includes(input.figure.models.join(", ")));
    assert.match(await report.locator("#analysis-results").textContent(), /Bliss_score/);
    execFileSync("Rscript", ["--vanilla","replay_report.R",file,path.join(out,"results.csv")]);
    await report.close();
    return input;
  };
  try {
    await page.goto(base);
    await compare();
    assert.equal(await page.locator("#comparisonSummary tbody tr").count(), 3);
    assert.equal(await page.locator("#comparisonWells tbody tr").count(), 49);
    await page.getByText(/opposite signs in 3 of 49/).waitFor();
    await page.screenshot({path:path.join(out,"preview.png"),fullPage:true});
    await page.locator("#comparisonTolerance").fill("5");
    await page.locator("#comparisonTolerance").press("Tab");
    await page.getByText(/opposite signs in 0 of 49/).waitFor();
    await page.locator('input[name=figureModels][value=HSA]').uncheck();
    await page.locator('input[name=figureModels][value=Loewe]').uncheck();
    await page.getByText("Choose at least two score panels.").waitFor();
    assert.equal(await page.locator("#downloadReport:visible").count(), 0);
    await page.locator('input[name=figureModels][value=ZIP]').check();
    await page.locator("#figureNumbers").check();
    await page.locator("#figureTitle").fill("Panel study & dose <A>");
    await page.locator("#figureTitle").press("Tab");
    await page.waitForFunction(() => {
      const src = document.querySelector("#figurePreview img")?.getAttribute("src");
      return src?.startsWith("data:image/svg+xml;base64,") && atob(decodeURIComponent(src.split(",")[1])).includes("Panel study &amp; dose &lt;A&gt;");
    });
    const svg = await fs.readFile(await save("downloadFigureSVG"),"utf8");
    assert.match(svg, /<text/);
    assert.match(svg, /Panel study &amp; dose &lt;A&gt;/);
    assert.match(svg, /ZIP/);
    assert.doesNotMatch(svg, /Loewe|<image/);
    assert.equal((await fs.readFile(await save("downloadFigurePDF"))).subarray(0,4).toString(), "%PDF");
    await page.locator("#showReportPlots").check();
    await page.locator("#reportPreview #single-agents").waitFor();
    await page.locator("#reportPreview #scores-back").check();
    assert.ok(await page.locator("#reportPreview #scores .back").isVisible());
    const sample = await checkReport();
    assert.deepEqual(sample.figure.models, ["Bliss","ZIP"]);
    assert.equal(sample.tolerance_pp,5);
    assert.equal(sample.figure.title,"Panel study & dose <A>");
    console.log("PASS: model comparison, flags, panel selection, SVG/PDF, offline report and replay");
    const records = JSON.parse(await fs.readFile("www/catalogue/records.json","utf8"));
    const published = records.find(d=>d.kind==="inhibition");
    await page.goto(new URL("?example="+published.id,base).href);
    await page.locator("#published-editor summary").click();
    const well = page.locator("#published-editor input").last();
    await well.fill("31.125");
    await page.locator("#apply-published").click();
    await page.getByText("Session edits applied").waitFor();
    await compare();
    const edited = await checkReport();
    assert.equal(edited.source.id,published.id);
    assert.equal(edited.source.edited,true);
    assert.equal(edited.source.paper[2],published.paper[2]);
    assert.equal(edited.settings.data_type,"inhibition_percent");
    assert.equal(edited.replicates[0].at(-1).at(-1),"31.125");
    await page.goto(new URL("?example="+records.find(d=>d.kind==="growth").id,base).href);
    await page.locator("#growthPlot:visible").waitFor();
    await tab("Compare models");
    await page.getByText("Dose map unavailable").waitFor();
    assert.equal(await page.locator("#downloadReport:visible,#figurePreview:visible").count(),0);
    assert.deepEqual(errors, []);
    console.log("PASS: edited study provenance, replay and unmapped archive guard");
  } finally {
    await browser.close();
  }
})().catch(error=> { console.error(error); process.exitCode=1; });
