# Fixed entry point. The Python bridge supplies validated JSON on stdin.
source("SynergyCalculations.R")
source("Make3DPlotFunctions.R")
source("Comparison.R")
source("AnalysisReport.R")

render_single <- function(p, res, path) {
  png(path, width = 800, height = 600, res = 120)
  on.exit(dev.off())
  title <- paste(p$drug_a, "+", p$drug_b, "Synergy")
  switch(p$plot_engine,
    "2d_ggplot" = print(ggplot_synergy_heatmap(res, p$synergy_model, p$orientation, p$theme_preset, title,
                                flip_x = p$flip_x, flip_y = p$flip_y, flip_z = p$flip_z)),
    "1d_curves" = print(ggplot_single_agent_fits(res, p$theme_preset)),
    "2d_isobologram" = print(ggplot_isobologram(res, p$theme_preset, title, flip_x = p$flip_x, flip_y = p$flip_y)),
    "3d_base" = raw_plot(res, p$synergy_model, p$theme_preset, theta = p$theta, phi = p$phi,
                         flip_x = p$flip_x, flip_y = p$flip_y, flip_z = p$flip_z),
    stop("Unknown plot engine"))
}

p <- jsonlite::parse_json(readLines("stdin", n = 1, warn = FALSE), simplifyVector = TRUE)
xx <- p$matrix
dimnames(xx) <- list(paste0(p$concentrations_b, p$unit_b), paste0(p$concentrations_a, p$unit_a))
settings <- list(data_type = p$data_type, use_fit = p$use_fit,
                 control_row = p$control_row, control_col = p$control_col,
                 baseline_method = p$baseline_method, fici_endpoint = p$fici_endpoint)
res <- do.call(calculate_synergy, c(list(xx = xx), settings))
res$condition_A <- p$drug_a
res$condition_B <- p$drug_b
if (nzchar(p$unit_a)) res$axis_label_A <- paste0(p$drug_a, " (", p$unit_a, ")")
if (nzchar(p$unit_b)) res$axis_label_B <- paste0(p$drug_b, " (", p$unit_b, ")")

cmp <- compare_models(res, p$figure$tolerance_pp)
path <- commandArgs(trailingOnly = TRUE)[[1]]
if (p$plot_engine == "comparison") {
  o <- p$figure
  opt <- figure_settings(o$models, o$columns, o$title, o$palette, o$numbers, o$highlight,
                         p$flip_x, p$flip_y, o$panel_size)
  figure <- comparison_figure(res, cmp, opt)
  if (p$format == "html") {
    snapshot <- analysis_input(list(xx), res, settings, list(label = "MCP input"), opt, cmp$tolerance)
    write_analysis_report(path, res, cmp, figure_uri(figure), snapshot)
  } else {
    write_figure(figure, path, p$format)
  }
} else {
  render_single(p, res, path)
}
scores <- if (p$synergy_model == "Data") res$raw_inhibition else res[[p$synergy_model]]$scores
stats <- list(
  max_synergy = max(scores), min_synergy = min(scores), mean_synergy = mean(scores),
  minimum_fici = res$FICI$minimum, fici_interpretation = res$FICI$interpretation,
  fici_endpoint = res$FICI$endpoint,
  drug_a_ic50 = if (!is.null(res$single_fit_A)) sprintf("%.4f", res$single_fit_A[3]) else "N/A",
  drug_b_ic50 = if (!is.null(res$single_fit_B)) sprintf("%.4f", res$single_fit_B[3]) else "N/A",
  dose_labels_a = colnames(res$raw_inhibition), dose_labels_b = rownames(res$raw_inhibition),
  loewe_limited_wells = sum(res$Loewe$limited),
  comparison = list(summary_pp = cmp$summary, tolerance_pp = cmp$tolerance, note = comparison_note(cmp),
                    opposite_wells = sum(cmp$mask), combination_wells = nrow(cmp$wells)))
if (p$plot_engine == "comparison") stats$comparison$wells_pp <- cmp$wells
cat(jsonlite::toJSON(stats, auto_unbox = TRUE, digits = NA, na = "null"))
