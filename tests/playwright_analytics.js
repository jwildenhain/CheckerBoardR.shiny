// Exercise the actual tracker, keeping the test suite out of GA4.
const assert = require("node:assert/strict");
const fs = require("node:fs");
const {chromium} = require("playwright");
const base = process.env.CHECKERBOARDR_URL || "http://127.0.0.1:3867/";
const records = JSON.parse(fs.readFileSync("www/catalogue/records.json"));
const additions = records.filter(d=>d.study==="wildenhain").slice(-6);
const host = new URL(base).hostname;
const privacyMarker = "UNPUBLISHED_PRIVATE_MARKER";
(async () => {
  const browser = await chromium.launch();
  const page = await browser.newPage();
  const errors = [];
  const events = [];
  page.on("pageerror", e => errors.push(e.message));
  page.setDefaultTimeout(30000);
  const goto = path => page.goto(new URL(path,base).href);
  await page.route(/googletagmanager\.com|google-analytics\.com|analytics\.google\.com|doubleclick\.net/,route =>
    route.fulfill({status:200,contentType:"application/javascript",body:""}));
  if (["localhost","127.0.0.1"].includes(host)) {
    await page.route("**/checkerboard-analytics.js*",async route=>{
      const response=await route.fetch();
      const body=(await response.text()).replace('"checkerboardr.chemgrid.org"',JSON.stringify(host));
      await route.fulfill({response,body});
    });
  }
  await page.exposeFunction("collectEvent", (name, params) => events.push([name,params]));
  await page.addInitScript(()=>{
    window.dataLayer=[];
    window.gtag=function() {
      window.dataLayer.push(arguments);
      if(arguments[0]==="event") window.collectEvent(arguments[1], arguments[2]);
    };
  });
  const wait = (name,key,val) => page.waitForFunction(([name,k,v]) =>
    window.dataLayer.some(x=>x[0]==="event" && x[1]===name && (!k || x[2][k]===v)),[name,key,val]);
  const count = name => page.evaluate(n=>window.dataLayer.filter(x=>x[0]==="event" && x[1]===n).length,name);
  const click = selector => page.locator(selector).click();
  const tab = name=>click('a[data-value="'+name+'"]');
  const select = (id,value) => page.locator("#"+id).evaluate((e,v)=>e.selectize.setValue(v),value);
  const download = selector => Promise.all([page.waitForEvent("download"),click(selector)]);
  try {
    assert.equal(additions.length,6);
    await goto("checkerboard-synergy-guide.html");
    await wait("guide_view");
    assert.equal(await count("page_view"),1);
    await goto("catalogue/index.html?search="+privacyMarker);
    await wait("page_view");
    assert.equal(await page.inputValue("#search"),privacyMarker);
    assert(!page.url().includes(privacyMarker));
    await page.fill("#search",privacyMarker+"2");
    await wait("catalogue_search","public_term","other");
    assert(!page.url().includes(privacyMarker));
    await page.reload();
    assert.equal(await page.inputValue("#search"),privacyMarker+"2");
    await page.fill("#search","Butamben");
    await wait("catalogue_search","public_term","Butamben");
    await page.fill("#search","");
    await page.selectOption("#study",{label:"Wildenhain et al. (2015) · ChemGRID"});
    await wait("catalogue_filter","result_count",26);
    await click('[data-sort=surface]');
    await wait("catalogue_sort","sort_direction","descending");
    await click('a[href="'+additions[0].id+'.html"]');
    await wait("dataset_view","dataset_id",additions[0].id);
    assert(events.some(([n,d])=>n==="dataset_select" && d.dataset_id===additions[0].id));
    await page.locator('a[href^="matrices/"]').evaluate(a=>{a.addEventListener("click",e=>e.preventDefault());a.click()});
    await wait("dataset_download","download_type","source");
    await click('a[href^="../?example="]');
    await wait("dataset_open","dataset_id",additions[0].id);
    await wait("web_analysis_complete","analysis_type","published");
    assert(events.some(([n,d])=>n==="dataset_launch" && d.dataset_id===additions[0].id));
    assert.equal(await count("page_view"),1);
    assert.equal(await count("web_app_start"),1);
    assert.equal(await count("web_analysis_complete"),1);
    assert.deepEqual(await page.locator("#growthPlot").evaluate(plot=>plot.data[0].z),
      JSON.parse(fs.readFileSync("catalogue/chemgrid.json")).find(d=>d.archive_id===additions[0].archive_id).growth);
    await click("#publishedEditor summary");
    const field=page.locator("#published-editor input").first();
    await field.fill("");
    await click("#apply-published");
    await wait("analysis_failed","reason","invalid_edit");
    await field.fill("0.123456789");
    await click("#apply-published");
    await wait("dataset_edit");
    await wait("web_analysis_complete","analysis_type","edit");
    await page.check("#growthView input[value=surface]");
    await wait("visualization_select","visualization","surface");
    await wait("visualization_view","visualization","surface");
    await click("#publishedEditor summary");
    await download("#downloadPublished");
    await wait("dataset_download","download_type","edited");
    await click("#resetPublished");
    await wait("dataset_reset");
    assert.equal(await count("web_analysis_complete"),2);
    console.log("PASS: guide, search, filters, sort, opening a registered pair, edit validation, growth views, CSV and reset");
    for (const r of additions.slice(1)) {
      await goto("?example="+r.id);
      await wait("web_analysis_complete","dataset_id",r.id);
      const z=await page.locator("#growthPlot").evaluate(plot=>plot.data[0].z);
      const original=JSON.parse(fs.readFileSync("catalogue/chemgrid.json")).find(d=>d.archive_id===r.archive_id);
      assert.deepEqual(z,original.growth);
      assert.equal(await page.locator("#checkerboardStatsTable:visible").count(),0);
    }
    console.log("PASS: all six new pairs opened and original plate order retained");
    await goto("fici-calculator.html");
    await wait("fici_view");
    assert.equal(await count("web_analysis_complete"),0);
    await page.fill("#drug-a",privacyMarker);
    await page.fill("#mic-a","0");
    await click("#fici-form button[type=submit]");
    await wait("analysis_failed","analysis_type","fici");
    await click('[data-preset="indiff"]');
    await wait("fici_preset","preset","indiff");
    await wait("web_analysis_complete","analysis_type","fici");
    await page.fill("#mic-b","2.123456789");
    await click("#fici-form button[type=submit]");
    await page.waitForTimeout(900);
    assert.equal(await count("web_analysis_complete"),2);
    assert.equal(await count("web_app_start"),1);
    console.log("PASS: FICI default excluded, invalid input, preset, changes and submit deduplicated");
    await goto("?example=cokol-rapamycin-tacrolimus-s-cerevisiae-by4741-dataset-rap-tac-txt");
    await wait("web_analysis_complete","study","cokol");
    for(const model of ["Loewe","ZIP","HSA","Consensus","Bliss"]) {
      await select("synergyModel",model);
      await wait("model_select","model",model);
      await wait("visualization_view","model",model);
    }
    await select("plotEngine","3d_plotly");
    await wait("visualization_view","visualization","3d_plotly");
    await download("#downloadMatrixCSV");
    await wait("web_result_download","output_format","csv");
    assert.equal(await count("web_analysis_complete"),1);
    // Switching to an empty upload must not log a failed preview or a
    // successful empty 3D plot, even with the comparison tab open.
    await tab("Data upload");
    await page.check('input[name=dataInput][value="2"]');
    await tab("Data visualization");
    await tab("Compare models");
    await page.locator("#comparisonStatus").filter({hasText:"Choose a checkerboard under Data upload."}).waitFor();
    assert.equal(await page.locator("#downloadReport:visible").count(),0);
    assert(!events.some(([n,d])=>n==="visualization_view" && d.data_source==="upload"));
    assert.equal(await count("output_error"),0);
    await tab("Data upload");
    await page.check('input[name=dataInput][value="3"]');
    await page.fill("#myData",fs.readFileSync("antagonism.csv","utf8"));
    await page.locator("#filetable tbody tr").first().waitFor();
    await tab("Data visualization");
    await wait("web_analysis_complete","analysis_type","paste");
    await tab("Compare models");
    await wait("visualization_view","visualization","comparison");
    await page.fill("#figureTitle",privacyMarker);
    await page.locator("#figureTitle").press("Tab");
    await download("#downloadReport");
    await wait("web_result_download","output_format","html");
    await download("#downloadFigureSVG");
    await wait("web_result_download","output_format","svg");
    await tab("Data upload");
    await page.check('input[name=dataInput][value="2"]');
    await page.setInputFiles('#upload',{name:privacyMarker+".csv",mimeType:"text/csv",buffer:fs.readFileSync("antagonism.csv")});
    await wait("file_upload");
    await page.locator("#filetable tbody tr").first().waitFor();
    await tab("Data visualization");
    await wait("web_analysis_complete","analysis_type","upload");
    assert.equal(events.filter(([n,d])=>n==="web_analysis_complete" && d.analysis_type==="upload").length,1);
    assert(!events.some(([n,d])=>n==="analysis_failed" && d.analysis_type==="upload"));
    await tab("Data upload");
    await page.check('input[name=dataInput][value="3"]');
    await page.fill("#myData",privacyMarker);
    await page.evaluate(()=>window.dispatchEvent(new PageTransitionEvent("pagehide")));
    await wait("analysis_abandoned","reason","page_exit");
    assert(!events.some(([n,d])=>["upload","paste"].includes(d.data_source) && d.dataset_id));
    assert(!JSON.stringify(events).includes(privacyMarker));
    assert(!JSON.stringify(events).includes("123456789"));
    for(const [,d] of events) {
      assert.deepEqual(d.send_to,["G-KFX6ZPPV76","G-LMCPLNFJPV"]);
      assert(!d.page_location.includes("?"));
    }
    assert.deepEqual(errors,[]);
    console.log("PASS: model selection, scored plots, result export, paste, upload, abandonment, private fields and both destinations");
  } catch(err) {
    console.error(page.url(),events.slice(-12).map(([n,d])=>[n,d.analysis_type,d.model,d.visualization,d.reason,d.control_name]),errors);
    throw err;
  } finally {await browser.close();}
})().catch(err=>{console.error(err);process.exitCode=1;});
