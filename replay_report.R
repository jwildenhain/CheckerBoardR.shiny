# Run from the matching repository checkout. Only read text nodes, never code.
source("SynergyCalculations.R")
args <- commandArgs(trailingOnly = TRUE)
if (!length(args) %in% 2:3 || !grepl("\\.csv$", args[2], ignore.case = TRUE))
  stop("Usage: Rscript --vanilla replay_report.R report.html results.csv [figure.svg|figure.pdf]")
stopifnot(file.exists(args[1]), file.size(args[1]) <= 32 * 1024^2)
doc <- xml2::read_html(readBin(args[1], "raw", file.size(args[1])), options = c("NONET", "NOERROR", "NOWARNING"), encoding = "UTF-8")
text_at <- function(id) xml2::xml_text(xml2::xml_find_first(doc, paste0("//*[@id='", id, "']")))
input <- jsonlite::parse_json(text_at("analysis-input"), simplifyVector = FALSE)
stopifnot(identical(input$schema, "checkerboardr-1"),
          identical(input$engine_md5, unname(tools::md5sum("SynergyCalculations.R"))),
          length(input$rows) %in% 2:64, length(input$columns) %in% 2:64,
          length(input$replicates) %in% 1:25)
matrices <- lapply(input$replicates, function(rows) {
  stopifnot(length(rows) == length(input$rows), all(lengths(rows) == length(input$columns)))
  matrix(as.numeric(unlist(rows)), nrow = length(rows), byrow = TRUE,
         dimnames = list(unlist(input$rows), unlist(input$columns)))
})
s <- input$settings
common <- list(data_type = s$data_type, use_fit = s$use_fit,
               control_row = s$control_row, control_col = s$control_col,
               baseline_method = s$baseline_method, fici_endpoint = s$fici_endpoint)
if (length(matrices) > 1) {
  stopifnot(s$iterations %in% 20:5000, identical(s$seed, 123L))
  res <- do.call(calculate_replicate_synergy, c(list(matrices = matrices, iterations = s$iterations,
                                                    seed = s$seed), common))
} else {
  res <- do.call(calculate_synergy, c(list(xx = matrices[[1]]), common))
}
res$condition_A <- input$drug_a
res$condition_B <- input$drug_b
output <- build_matrix_export(res)
csv <- paste(capture.output(write.csv(output, row.names = FALSE, na = "")), collapse = "\n")
if (!identical(csv, text_at("analysis-results"))) stop("Recomputed results differ from the report.")
if (length(args) == 3) {
  source("Make3DPlotFunctions.R")
  source("Comparison.R")
  format <- tolower(tools::file_ext(args[3]))
  stopifnot(format %in% c("svg", "pdf"))
  res$axis_label_A <- input$axes$axis_a
  res$axis_label_B <- input$axes$axis_b
  o <- input$figure
  options <- figure_settings(unlist(o$models), o$columns, o$title, o$palette, o$numbers, o$highlight,
                             o$flip_x, o$flip_y, o$panel_size)
  figure <- comparison_figure(res, compare_models(res, input$tolerance_pp), options)
  write_figure(figure, args[3], format)
}
writeLines(csv, args[2])
message("Verified ", nrow(output), " wells against the embedded results.")
