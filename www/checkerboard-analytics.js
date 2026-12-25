// CheckerBoardR owns the GA4 lifecycle for these pages. Keep the ChemGRID
// destinations and weekly event names, with one loader and one explicit view.
(() => {
  "use strict";
  if (location.hostname !== "checkerboardr.chemgrid.org" || window.__chemgridAnalyticsLoaded ||
      /SleepBot|meta-webindexer|Baiduspider|bingbot|PetalBot|Applebot|UptimeRobot|Sogou web spider|GoogleOther|Googlebot|crawler|spider|bot\b/i.test(navigator.userAgent)) return;
  window.__chemgridAnalyticsLoaded = true;
  const destinations = ["G-KFX6ZPPV76", "G-LMCPLNFJPV"];
  const $ = selector => document.querySelector(selector);
  const canonical = $('link[rel="canonical"]');
  const path = canonical ? new URL(canonical.href).pathname : "/";
  const section = $("table.results") ? "catalogue" : $("#fici-form") ? "fici" :
    path.startsWith("/catalogue/") ? "dataset" : path.endsWith("guide.html") ? "guide" : "app";
  // GA enhanced search can inspect the document URL independently of page_location.
  // The catalogue has already moved free text to history.state before this script.
  const url = new URL(location.href);
  for (const key of ["q","s","search","query","keyword"]) url.searchParams.delete(key);
  if (url.search !== location.search) history.replaceState(history.state, "", url.href);
  const defaults = {
    app_name: "checkerboardr", interface: "web", page_type: section,
    page_location: location.origin + path, page_path: "/apps/checkerboardr" + path,
    page_referrer: document.referrer ? new URL(document.referrer).origin : "",
    page_title: section === "app" ? "CheckerboardR" : document.title
  };
  window.dataLayer = window.dataLayer || [];
  const tag = window.gtag = window.gtag || function () { window.dataLayer.push(arguments); };
  tag("js", new Date());
  tag("set", defaults);
  for (const id of destinations) tag("config", id, {
    ...defaults, send_page_view: false, cookie_domain: "chemgrid.org",
    allow_google_signals: false, allow_ad_personalization_signals: false
  });
  const loader = document.createElement("script");
  loader.async = true;
  loader.src = "https://www.googletagmanager.com/gtag/js?id=" + destinations[0];
  document.head.append(loader);

  // Only static catalogue markup or metadata resolved by the Shiny registry
  // supplies compound names. Never read a query parameter as an identifier.
  function dataset(id, pair) {
    return {dataset_id: id, study: id.split("-")[0], drug_pair: pair};
  }
  let context = section === "dataset"
    ? dataset(path.split("/").pop().replace(/\.html$/, ""), $("h1").textContent) : {};
  function send(name, props = {}) {
    tag("event", name, {...defaults, ...context, ...props, send_to: destinations, transport_type: "beacon"});
  }
  send("page_view");
  send("app_view", {view_name: section});
  if (section === "dataset") send("dataset_view");
  if (section === "guide") send("guide_view");

  // One outstanding action per page. Only an explicit action can complete,
  // fail or be abandoned. Never count an automatic sample or initial preset.
  let pending;
  function finish(outcome, extra = {}) {
    if (!pending) return;
    send(outcome, {...pending, ...extra});
    pending = null;
  }
  function begin(type, extra = {}) {
    if (pending?.analysis_type === type) return;
    finish("analysis_abandoned", {reason: "superseded"});
    pending = {analysis_type: type, ...extra};
    send("analysis_start", pending);
  }
  window.addEventListener("pagehide", () => finish("analysis_abandoned", {reason: "page_exit"}));

  document.addEventListener("click", e => {
    const link = e.target.closest("a[href]");
    if (!link || link.classList.contains("disabled") || link.getAttribute("aria-disabled") === "true") return;
    const href = link.getAttribute("href");
    if (section === "dataset") {
      if (href.startsWith("../?example=")) send("dataset_launch");
      else if (href.startsWith("matrices/")) send("dataset_download", {output_format: "csv", download_type: "source"});
      else if (href.startsWith("https://doi.org/")) send("paper_open");
      else if (href.startsWith("https://")) send("source_open");
    }
    if (section === "guide" || section === "fici") {
      if (link.pathname === "/") send("app_launch");
      if (link.pathname === "/catalogue/index.html") send("catalogue_launch");
    }
  }, true);

  if (section === "catalogue") {
    const rows = [...document.querySelectorAll(".results tbody tr")];
    const count = () => rows.filter(row => !row.hidden).length;
    // Match an exact public name locally. Unrecognised free text never leaves the page.
    const terms = new Map([["chemgrid","ChemGRID"]]);
    for (const row of rows) {
      for (const term of [row.dataset.studyId, ...row.cells[0].textContent.trim().split(" × "), row.dataset.study]) {
        terms.set(term.toLowerCase(), term);
      }
    }
    const search = $("#search");
    let timer;
    function flush() {
      if (!timer) return;
      clearTimeout(timer);
      timer = null;
      const text = search.value.trim().toLowerCase();
      send("catalogue_search", {result_count: count(), public_term: terms.get(text) || (text ? "other" : "clear")});
    }
    search.addEventListener("input", () => {
      clearTimeout(timer);
      timer = setTimeout(flush, 600);
    });
    search.addEventListener("change", flush);
    window.addEventListener("pagehide", flush);
    // Bubble after search.js updates visibility and aria-sort.
    document.addEventListener("input", e => {
      const field = e.target;
      if (["study", "paper", "bliss"].includes(field.id)) {
        send("catalogue_filter", {filter_name: field.id, filter_value: field.value || "all", result_count: count()});
      }
    });
    document.addEventListener("click", e => {
      const header = e.target.closest("button[data-sort]");
      if (header) send("catalogue_sort", {sort_column: header.dataset.sort,
        sort_direction: header.closest("th").getAttribute("aria-sort"), result_count: count()});
      const link = e.target.closest('a[href$=".html"]');
      if (!link || !link.closest(".results, .examples") || link.pathname.endsWith("index.html")) return;
      flush();
      const id = link.pathname.split("/").pop().slice(0, -5);
      const row = rows.find(item => item.querySelector("a").pathname === link.pathname);
      if (row) send("dataset_select", dataset(id, row.cells[0].textContent.trim()));
    });
    return;
  }

  if (section === "fici") {
    send("fici_view");
    let timer, started = false;
    function result() {
      clearTimeout(timer);
      const valid = !$("#fici-form :invalid") && Number.isFinite(Number.parseFloat($("#out-fici").textContent));
      finish(valid ? "web_analysis_complete" : "analysis_failed", valid ? {} : {reason: "invalid_input"});
    }
    function request(action, wait) {
      if (!started) { send("web_app_start"); started = true; }
      if (pending?.analysis_type === "fici") pending.action = action;
      else begin("fici", {action});
      clearTimeout(timer);
      timer = setTimeout(result, wait);
    }
    $("#fici-form").addEventListener("input", e => {
      if (e.target.type === "number" || e.target.tagName === "SELECT") request("input", 800);
    });
    $("#fici-form").addEventListener("submit", () => request("calculate", 0));
    document.addEventListener("click", e => {
      const preset = e.target.closest("[data-preset]");
      if (preset) {
        send("fici_preset", {preset: preset.dataset.preset});
        request("preset", 0);
      }
      if (e.target.closest("#add-well")) send("fici_well_add");
      if (e.target.closest(".remove-row")) { send("fici_well_remove"); request("remove", 0); }
    });
    return;
  }
  if (section !== "app" || !window.jQuery) return;
  const doc = window.jQuery(document);
  const allowed = {
    synergyModel: ["Bliss", "HSA", "Loewe", "ZIP", "Consensus", "Data"],
    plotEngine: ["2d_ggplot", "3d_plotly", "1d_curves", "2d_isobologram", "3d_base"],
    plotValue: ["score", "reference", "observed", "fitted", "original"],
    growthView: ["heatmap", "surface"]
  };
  const choice = name => {
    const v = name === "growthView" ? $('input[name=growthView]:checked')?.value : $("#" + name)?.value;
    return allowed[name].includes(v) ? v : "unknown";
  };
  const source = () => ["unknown","sample","upload","paste","published"][$("input[name=dataInput]:checked")?.value] || "unknown";
  const growth = () => source() === "published" && $("#publishedEditor [data-kind=growth]");
  const current = () => ({data_source: source(), model: growth() ? "growth" : choice("synergyModel"),
    visualization: growth() ? choice("growthView") : choice("plotEngine")});
  const comparisonView = () => ({data_source:source(),model:"multiple",visualization:"comparison"});
  let loadedId, edited = false, lastView, earlyPlot;
  function rendered(output) {
    // Shiny may send the plot before the asynchronously inserted editor.
    if (source() === "published" && !loadedId) {
      earlyPlot = output;
      return;
    }
    if (!!growth() !== (output === "growthPlot")) return;
    const view = output === "figurePreview" ? comparisonView() : current();
    if (output !== "growthPlot" && (output === "plotlyPlot") !== (view.visualization === "3d_plotly")) return;
    const key = JSON.stringify([view,loadedId]);
    if (lastView !== key) {
      send("visualization_view", view);
      lastView = key;
    }
    finish("web_analysis_complete", view);
  }
  function registered() {
    const element = $("#publishedEditor [data-dataset]");
    if (!element || source() !== "published") return;
    context = dataset(element.dataset.dataset, element.dataset.pair);
    if (loadedId === context.dataset_id) return;
    loadedId = context.dataset_id;
    send("dataset_open", current());
    begin("published", current());
    if (earlyPlot) {
      rendered(earlyPlot);
      earlyPlot = null;
    }
  }
  const reported = new Set();
  const failed = new Set();
  const resultIds = ["ggplotPlot", "plotlyPlot", "growthPlot", "figurePreview", "checkerboardStatsTable", "filetable"];
  doc.one("shiny:connected", () => {
    send("web_app_start");
    send("app_session_start");
    const active = $(".nav-tabs li.active a");
    if (active) send("tab_view", {tab_name: active.dataset.value.toLowerCase().replace(/ /g,"_")});
    new MutationObserver(registered).observe($("#publishedEditor"), {subtree:true, childList:true});
    registered();
    window.Shiny.addCustomMessageHandler("catalogue-action", action => {
      if (action === "unknown") send("dataset_not_found");
      if (action === "invalid") finish("analysis_failed", {reason: "invalid_edit"});
      if (action === "applied" || action === "restored") {
        edited = action === "applied";
        send(edited ? "dataset_edit" : "dataset_reset", current());
      }
    });
  });
  doc.on("shiny:disconnected", () => finish("analysis_abandoned", {reason:"disconnect"}));
  doc.on("shown.bs.tab", 'a[data-toggle="tab"]', e => {
    const name = e.target.dataset.value;
    if (!name) return;
    send("tab_view", {tab_name: name.toLowerCase().replace(/ /g,"_")});
    if (["Data visualization","Compare models"].includes(name) && source() === "sample" && !lastView) begin("sample", current());
  });
  doc.on("change", "input,select,textarea", e => {
    const el = e.target;
    const control = el.name || el.id;
    if (!control || el.closest("#published-editor")) return;
    // Ignore updates sent back by the server (axis labels, choice lists).
    if (e.originalEvent) send("input_change", {control_name: control.toLowerCase(), control_type: el.type});
    if (control === "dataInput") {
      if (source() !== "published") {
        finish("analysis_abandoned", {reason: "source_change"});
        context = {}; loadedId = null; earlyPlot = null;
      } else registered();
      send("source_select", {data_source: source()});
    }
    if (control === "upload" && el.files?.length) {
      send("file_upload", {control_name:"upload", file_count:el.files.length});
      begin("upload", current());
    }
    if (control === "sampleData" && source() === "sample") begin("sample", current());
    if (control === "synergyModel") send("model_select", current());
    if (control === "plotEngine" || control === "growthView") send("visualization_select", current());
    if (control === "plotValue" && choice(control) !== "unknown" && lastView)
      send("matrix_select", {...current(), matrix_type: choice(control)});
    if (control === "ficiEndpoint") send("fici_endpoint_change");
  });
  document.addEventListener("input", e => {
    if (e.target.id === "myData" && e.target.value.trim()) begin("paste", current());
  });
  document.addEventListener("click", e => {
    const button = e.target.closest(".action-button");
    if (button) send("app_action", {control_name:button.id.toLowerCase()});
    if (e.target.closest("#launchVisualization") && source() === "sample" && !lastView) begin("sample", current());
    if (e.target.closest("#apply-published")) begin("edit", current());
    if (e.target.closest("#resetPublished")) send("dataset_reset_request");
    const link = e.target.closest("a.shiny-download-link[href]");
    if (!link || !link.getAttribute("href") || link.matches(".disabled,[aria-disabled=true]")) return;
    if (/^downloadSample\d+$/.test(link.id)) send("sample_download", {control_name:link.id.toLowerCase()});
    if (link.id === "downloadPublished") {
      send("dataset_download", {...current(), output_format:"csv", download_type:edited ? "edited" : "original"});
      return;
    }
    const format = {downloadPlotPDF:"pdf",downloadPlotSVG:"svg",downloadPlotEPS:"eps",downloadMatrixCSV:"csv",
      downloadFigureSVG:"svg",downloadFigurePDF:"pdf",downloadReport:"html"}[link.id];
    const panels = /^download(Figure|Report)/.test(link.id);
    if (!format || growth() || failed.has(panels ? "figurePreview" : format === "csv" ? "checkerboardStatsTable" : "ggplotPlot")) return;
    const view = panels ? comparisonView() : current();
    send("web_result_download", {...view,output_format:format});
    send("file_download", {control_name:link.id.toLowerCase(),file_extension:format,output_format:format});
  }, true);
  document.addEventListener("invalid", e => {
    if (e.target.closest("#published-editor")) finish("analysis_failed", {reason:"invalid_edit"});
  }, true);
  doc.on("shiny:error", e => {
    if (!resultIds.includes(e.name) || !e.error?.message) return;
    failed.add(e.name);
    if (pending) finish("analysis_failed", {reason:"output_error",output_name:e.name});
    else send("output_error", {output_name:e.name});
  });
  doc.on("shiny:value", e => {
    if (!e.value || e.value.error || !resultIds.includes(e.name)) return;
    failed.delete(e.name);
    if (!reported.has(e.name)) {
      reported.add(e.name);
      send("output_rendered", {output_name:e.name.toLowerCase()});
    }
    if (e.name === "filetable" || e.name === "checkerboardStatsTable") return;
    registered();
    rendered(e.name);
  });
})();
