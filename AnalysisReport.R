source("ReportPlots.R", local = TRUE)

# The portable input is plain JSON. Hold the original labels separately and
# serialize each measurement with round-trip precision, including replicates.
analysis_input <- function(matrices, res, settings, source, options, tolerance) {
  list(schema = "checkerboardr-1", version = "2.2.0", R = R.version.string,
       engine_md5 = unname(tools::md5sum("SynergyCalculations.R")),
       source = source, settings = settings, figure = options, tolerance_pp = tolerance,
       drug_a = res$condition_A, drug_b = res$condition_B, axes = get_condition_plot_labels(res),
       columns = colnames(res$raw_inhibition), rows = rownames(res$raw_inhibition),
       replicates = unname(lapply(matrices, function(m) {
         matrix(sprintf("%.17g", as.numeric(as.matrix(m))), nrow(m), ncol(m))
       })))
}

report_table <- function(df) {
  tags <- htmltools::tags
  tags$div(class = "scroll", tags$table(
    tags$thead(tags$tr(lapply(names(df), tags$th))),
    tags$tbody(lapply(seq_len(nrow(df)), function(i) {
      tags$tr(lapply(df, function(x) tags$td(if (is.double(x)) sprintf("%.3f", x[i]) else as.character(x[i]))))
    }))))
}

report_surfaces <- function(res, opts, response = FALSE) {
  tags <- htmltools::tags
  id <- if (response) "responses" else "scores"
  description <- paste(if (response) "3D observed inhibition and reference surfaces for" else
    "3D interaction scores for", paste(opts$models, collapse = ", "))
  view <- function(reverse) {
    tags$img(class = if (reverse) "back" else "front",
             src = report_surface_uri(res, opts, response, reverse),
             alt = paste(description, if (reverse) "from the opposite corner" else "from the front"))
  }
  tags$fieldset(id = id, class = "surfaces",
    tags$legend("Viewpoint"),
    tags$input(type = "radio", name = id, id = paste0(id, "-front"), checked = "checked"),
    tags$label(`for` = paste0(id, "-front"), "Front"),
    tags$input(type = "radio", name = id, class = "rotate", id = paste0(id, "-back")),
    tags$label(`for` = paste0(id, "-back"), "Opposite corner"),
    view(FALSE), view(TRUE))
}

report_agents <- function(res) {
  tags <- htmltools::tags
  agents <- single_agent_data(res)
  endpoint <- res$FICI$endpoint
  rows <- rbind(agents$A$points, agents$B$points)
  rows$x <- NULL
  cards <- lapply(agents, function(agent) {
    pts <- agent$points
    peak <- which.max(pts$Adjusted)
    tags$div(tags$strong(agent$label),
      tags$p(sprintf("Peak measured inhibition of %.2f%% at %s.", pts$Adjusted[peak], pts$Dose[peak])),
      tags$p(sprintf("First tested dose reaching %g%% inhibition · %s", 100 * endpoint, agent$endpoint)),
      tags$p(sprintf("Curve · %s, mean absolute deviation %.2f pp", agent$method,
                     mean(abs(pts$Adjusted - pts$Curve)))))
  })
  htmltools::tagList(
    tags$h2("Single-agent dose responses"),
    tags$p("Each point shows inhibition with the other drug at zero dose. The solid lines show the fitted or interpolated curves. ",
      sprintf("The dashed line marks the %g%% inhibition endpoint.", endpoint * 100),
      if (res$replicate_count > 1) " Points are replicate means with 95% bootstrap intervals. Curves use the mean adjusted response."),
    tags$img(id = "single-agents", src = figure_uri(single_agent_figure(agents, endpoint)),
             alt = "Single-agent inhibition at each concentration, with fitted or interpolated curves"),
    tags$div(class = "agent-cards", unname(cards)),
    tags$details(id = "single-doses", tags$summary("Inhibition at every single-agent dose (%)"),
      tags$p("Original and adjusted values show inhibition before and after baseline correction. Curve values are predictions at the same doses.",
             if (res$replicate_count > 1) " Lower and upper are the 95% bootstrap bounds for adjusted inhibition."),
      report_table(rows)))
}

report_visuals <- function(res, opts) {
  tags <- htmltools::tags
  tags$section(class = "report-visuals",
    tags$style(htmltools::HTML("
        .report-visuals img{width:100%;height:auto}
        .report-visuals .scroll{overflow:auto;max-height:24em}
        .report-visuals summary{cursor:pointer;color:#036887;font-weight:600;padding:.6em 0}
        .report-visuals table{width:100%;font-variant-numeric:tabular-nums}
        .report-visuals td,.report-visuals th{padding:6px 10px;border-bottom:1px solid #dde6ed}
        .agent-cards{display:grid;grid-template-columns:repeat(auto-fit,minmax(min(100%,320px),1fr));gap:1em}
        .agent-cards div{background:#f1f7fa;padding:1em;border-left:4px solid #096a90;overflow-wrap:anywhere}
        .agent-cards div+div{border-color:#ad4529} .agent-cards p{margin:.35em 0;font-size:.93em}
        .surfaces{border:0;min-width:0;margin:0;padding:0} .surfaces legend{float:left;font-weight:600;width:auto;font-size:inherit;border:0;margin:0}
        .surfaces input{margin:0 .4em 0 1.2em;accent-color:#036887} .surfaces label{cursor:pointer}
        .surfaces .back,.rotate:checked~.front{display:none} .rotate:checked~.back{display:block}
        .surfaces img{margin-top:.7em;clear:both} .surface-chart{overflow:auto} .surface-chart img{min-width:690px}
    ")),
      tags$h2("3D interaction scores"),
      tags$p("Height shows the signed score in percentage points. Each vertex represents a tested well. ",
        "The triangular faces use the mean of their three corner values. Both dose axes use equal spacing between wells. ",
        "Switch corners to see peaks or valleys hidden by the front of the surface."),
      tags$div(class = "surface-chart", report_surfaces(res, opts)),
      report_agents(res),
      tags$h2("Observed and expected inhibition"),
      tags$p("Compare the adjusted measurements with each model’s reference at the same doses. ",
        "These surfaces share an inhibition scale in percent. The single-agent edges show the response when the other drug is absent.",
        if ("ZIP" %in% opts$models) " ZIP scores use fitted combination responses in place of the measured values."),
      tags$div(class = "surface-chart", report_surfaces(res, opts, TRUE)))
}

write_analysis_report <- function(path, res, cmp, uri, input, visuals = report_visuals(res, input$figure)) {
  tags <- htmltools::tags
  s <- input$settings
  src <- input$source
  f <- res$FICI
  count <- if (res$replicate_count == 1) "one matrix" else sprintf("%d replicate matrices", res$replicate_count)
  results <- capture.output(write.csv(build_matrix_export(res), row.names = FALSE, na = ""))
  document <- tags$html(lang = "en",
    tags$head(tags$meta(charset = "utf-8"),
      tags$meta(name = "viewport", content = "width=device-width, initial-scale=1"),
      tags$meta(`http-equiv` = "Content-Security-Policy",
                content = "default-src 'none'; img-src data:; style-src 'unsafe-inline'; base-uri 'none'"),
      tags$title("CheckerBoardR analysis report"),
      tags$style(htmltools::HTML("
        body{font:16px/1.5 system-ui,sans-serif;color:#1b3447;margin:3em auto;padding:0 4%;max-width:1100px}
        h1,h2{line-height:1.15;overflow-wrap:anywhere} h2{margin-top:1.5em}
        .brand,a,summary{color:#036887;font-weight:600} img{width:100%;height:auto}
        table{width:100%;font-variant-numeric:tabular-nums;border-collapse:collapse}
        th,td{padding:6px 12px;text-align:right;border-bottom:1px solid #dde6ed}
        th:first-child,td:first-child{text-align:left} th{background:#edf6fa}
        .scroll,pre{overflow:auto;max-height:24em} summary{cursor:pointer;padding:.6em 0}
        @media print{body{font-size:10pt;margin:0} .scroll{max-height:none} img,table{break-inside:avoid}}
      "))),
    tags$body(
      tags$div(class = "brand", paste("CheckerBoardR", input$version, " / Analysis report")),
      tags$h1(paste(input$drug_a, "×", input$drug_b)),
      tags$p(src$label, if (!is.null(src$id)) paste(" ·", src$id),
             if (isTRUE(src$edited)) " · Session edits applied"),
      if (length(src$paper)) tags$p("Original study · ", paste(src$paper[1:2], collapse = ". "), " · ",
                                 tags$a(href = paste0("https://doi.org/", src$paper[[3]]), src$paper[[3]])),
      tags$p(comparison_note(cmp)),
      tags$img(src = uri, alt = paste("Score heatmaps for", paste(input$figure$models, collapse = ", "))),
      visuals,
      tags$h2("Model comparison"),
      tags$p("Scores and spreads use percentage points (pp). A positive score means more inhibition than expected.
        Counts exclude both zero-dose axes. Opposite signs require scores beyond both sides of the tolerance.
        This descriptive flag does not measure statistical significance."),
      report_table(cmp$summary),
      tags$details(tags$summary("Combination wells ordered by disagreement and spread"), report_table(cmp$wells)),
      tags$h2("Methods and endpoint"),
      tags$p(sprintf(paste("The analysis used %s of %d rows × %d columns (%s).",
                          "Column doses correspond to %s and row doses to %s."),
                     count, length(input$rows), length(input$columns), s$data_type,
                     input$drug_a, input$drug_b),
             if (s$data_type == "viability") sprintf(" Viability was normalized to row %d, column %d.", s$control_row, s$control_col),
             if (s$data_type == "inhibition") " Inhibition values were divided by 100 for each grid whose maximum exceeded 1.5.",
             if (s$data_type == "inhibition_percent") " Inhibition percentages were divided by 100.",
             if (s$use_fit) " Single-agent curves used 4PL fitting with monotonic interpolation as fallback."
             else " Single-agent curves used monotonic interpolation.",
             sprintf(" Baseline method = %s. Estimated baseline = %.6g. Correction applied = %s.",
                     res$baseline_method, res$baseline_value, res$baseline_applied),
             if (res$replicate_count > 1) sprintf(paste("Model scores average independently analysed replicates.",
               "Uncertainty uses %d bootstrap resamples with seed %d. FICI uses mean adjusted inhibition."),
               s$iterations, s$seed)),
      if (is.null(src$id)) tags$p("Check the dose labels against the original experiment. Unlabelled grids use ordinal positions starting at zero."),
      tags$p("Bliss uses independent inhibition. Loewe uses dose additivity. HSA uses the stronger single agent.
              Each comparison score is observed adjusted inhibition minus the corresponding reference."),
      tags$p(sprintf("Minimum FICI at %g%% inhibition = %s (%s).", f$endpoint * 100,
                     if (is.finite(f$minimum)) sprintf("%.5g", f$minimum) else "unavailable", f$interpretation)),
      tags$h2("Reproduce the analysis"),
      tags$p(input$R, " · SynergyCalculations.R MD5 ", input$engine_md5),
      tags$p("From the matching CheckerBoardR checkout, save this file as report.html and run"),
      tags$pre("Rscript --vanilla replay_report.R report.html results.csv figure.svg"),
      tags$details(tags$summary("Input matrices and settings (JSON)"),
        tags$pre(id = "analysis-input", as.character(jsonlite::toJSON(input, auto_unbox = TRUE,
          pretty = TRUE, digits = NA, null = "null")))),
      tags$details(tags$summary("All wells, reference effects, scores and FICI (CSV, fractional scale)"),
        tags$pre(id = "analysis-results", paste(results, collapse = "\n"))),
      tags$h2("Citation"),
      tags$p("Wildenhain J et al. Systematic chemical-genetic and chemical-chemical interaction datasets for prediction of compound synergism. Scientific Data 3, 160095 (2016). ",
             tags$a(href = "https://doi.org/10.1038/sdata.2016.95", "doi.org/10.1038/sdata.2016.95"))
    ))
  writeLines(enc2utf8(c("<!DOCTYPE html>", htmltools::doRenderTags(document))), path, useBytes = TRUE)
}
