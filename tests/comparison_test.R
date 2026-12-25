source("SynergyCalculations.R")
source("Make3DPlotFunctions.R")
source("Comparison.R")
source("AnalysisReport.R")
reject <- function(x) stopifnot(inherits(try(x, silent = TRUE), "try-error"))

# Rectangular, with both zero-dose axes away from the top-left.
m <- matrix(c(.2, .6, .1, .5, .7, 1, .4, .85, .38, .75, .18, .43), 3, byrow = TRUE,
            dimnames = list(c("2µM", "0µM", "1µM"), c("2nM", "0nM", "4nM", "1nM")))
settings <- list(data_type = "viability", use_fit = FALSE, control_row = 2L, control_col = 2L,
                 baseline_method = "none", fici_endpoint = .8)
r <- do.call(calculate_synergy, c(list(xx = m), settings))
cmp <- compare_models(r)
stopifnot(nrow(cmp$wells) == 6, !any(cmp$mask[2, ]), !any(cmp$mask[, 2]))
for (model in comparison_models) {
  actual <- cmp$wells[[model]]
  stopifnot(all.equal(actual, 100 * r[[model]]$scores[cbind(cmp$wells$B, cmp$wells$A)]),
            all.equal(mean(actual), cmp$summary$Mean[cmp$summary$Model == model]))
}
r$Bliss$scores[] <- 0
r$Loewe$scores[] <- -.02
r$HSA$scores[] <- .01
r$Bliss$scores[1, 4] <- .04
r$Loewe$limited[1, 4] <- TRUE
cmp <- compare_models(r, 1)
stopifnot(sum(cmp$mask) == 1, cmp$mask[1, 4], cmp$wells$Spread[1] == 6,
          cmp$wells$Loewe_limited[1], !any(compare_models(r, 2)$mask),
          all(cmp$summary$Positive + cmp$summary$Negative + cmp$summary$Neutral == 6))
stopifnot(identical(figure_ticks(c("0µM", "15.714285714µM"), c(0, 15.714285714), "B (µM)"),
                    c("0", "15.714")),
          identical(figure_ticks(c("1nM", "1.0000001nM"), c(1, 1.0000001), "A"),
                    c("1nM", "1.0000001nM")))
reject(compare_models(r, -1))
reject(figure_settings(models = c("ZIP", "ZIP")))
reject(figure_settings(columns = 1.5))
reject(figure_settings(palette = "invalid"))
opts <- figure_settings(flip_x = TRUE, flip_y = TRUE, numbers = TRUE)
fig <- comparison_figure(r, cmp, opts)
built <- ggplot_build(fig$plot)
outline <- built$data[[2]]
stopifnot(nrow(outline) == 3, all(outline$x == 1), all(outline$y == 3),
          all(abs(outline$xmax - outline$xmin - .94) < 1e-8),
          all(abs(outline$ymax - outline$ymin - .94) < 1e-8),
          identical(built$plot$scales$get_scales("fill")$limits, c(-4, 4)))
cat("PASS: interior-only summaries, threshold ties, flipped rectangular coordinates, one-cell outlines and scale\n")

settings$iterations <- 20L
settings$seed <- 123L
mats <- list(m, m * .9123456789123456)
res <- do.call(calculate_replicate_synergy, c(list(matrices = mats), settings))
res$condition_A <- 'A & B "batch"'
res$condition_B <- "C < D"
cmp <- compare_models(res)
uri <- figure_uri(comparison_figure(res, cmp, opts))
snapshot <- analysis_input(mats, res, settings, list(label = "Replicates"), opts, 0)
report <- tempfile(fileext = ".html")
csv <- tempfile(fileext = ".csv")
write_analysis_report(report, res, cmp, uri, snapshot)
stopifnot(system2("Rscript", c("--vanilla", "replay_report.R", shQuote(report), shQuote(csv))) == 0L,
          identical(readLines(csv), capture.output(write.csv(build_matrix_export(res), row.names = FALSE, na = ""))))
text <- readLines(report)
writeLines(sub("Bliss_score", "changed", text, fixed = TRUE), report)
stopifnot(system2("Rscript", c("--vanilla", "replay_report.R", shQuote(report), shQuote(csv)),
                  stdout = FALSE, stderr = FALSE) != 0L)
cat("PASS: exact replicate replay, UTF-8 and literal labels, bootstrap CSV and mismatch detection\n")

# The single-agent series must come from the zero-dose axes even for a
# rectangular grid with reordered doses and a different unit on each axis.
agents <- single_agent_data(res)
a <- order(res$conc_A)
b <- order(res$conc_B)
stopifnot(identical(agents$A$points$Dose, colnames(m)[a]),
          identical(agents$B$points$Dose, rownames(m)[b]),
          all.equal(agents$A$points$Adjusted, unname(100 * res$adjusted_inhibition[2, a])),
          all.equal(agents$B$points$Adjusted, unname(100 * res$adjusted_inhibition[b, 2])),
          all.equal(agents$A$points$Lower, unname(100 * res$replicate_statistics$Data$observed$ci_lower[2, a])),
          identical(agents$A$method, "monotonic interpolation"))
# Projection preserves vertex heights and dose orientation in both views.
z <- matrix(c(-10, 0, 10, 5, 2, -1), nrow = 2)
front <- surface_mesh(z, c(-10, 10))
back <- surface_mesh(z, c(-10, 10), TRUE)
stopifnot(nrow(front) == 12, all(front$x == -back$x),
          all.equal(front$y[1], 0), all.equal(back$y[1], .86),
          identical(front$value, back$value),
          all.equal(front$value[1], mean(z[c(1, 3, 2)])))
scores <- surface_figure(res, opts)
responses <- surface_figure(res, opts, response = TRUE)
score_mesh <- scores$plot$layers[[3]]$data
stopifnot(identical(levels(score_mesh$panel), opts$models),
          identical(levels(responses$plot$layers[[3]]$data$panel), c("Observed inhibition", paste(opts$models, "reference"))),
          all.equal(score_mesh$value[1], mean(100 * res$Bliss$scores[cbind(c(3,3,2),c(4,3,4))])),
          identical(scores$plot$scales$get_scales("fill")$limits,
                    comparison_figure(res, cmp, opts)$plot$scales$get_scales("fill")$limits))
cat("PASS: dose axes, replicate intervals, flipped 3D data, scales and both projections\n")
