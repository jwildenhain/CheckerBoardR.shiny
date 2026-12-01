# Cross-check the extraction mathematics independently with the production R engine.
source("SynergyCalculations.R")
entries <- jsonlite::fromJSON("www/catalogue/records.json", simplifyVector = FALSE)
stopifnot(length(entries) == 396L)
check_entry <- function(r) {
  path <- file.path("www/catalogue/matrices", paste0(r$id, ".csv"))
  x <- read.csv(path, row.names = 1, check.names = FALSE, fileEncoding = "UTF-8")
  stopifnot(nrow(x) == r$rows, ncol(x) == r$cols, all(is.finite(as.matrix(x))),
            all(diff(extract_concentration(colnames(x))) > 0),
            all(diff(extract_concentration(rownames(x))) > 0))
  kind <- if (r$kind == "viability") "viability" else "inhibition_percent"
  result <- calculate_synergy(x, data_type = kind, use_fit = FALSE)
  interior <- 100 * result$Bliss$scores[-1, -1]
  stopifnot(abs(mean(interior) - r$score) < 1e-8,
            abs(min(interior) - r$low[[1]]) < 1e-8,
            abs(max(interior) - r$high[[1]]) < 1e-8)
  TRUE
}
workers <- as.integer(Sys.getenv("CHECKERBOARDR_AUDIT_WORKERS", "1"))
checks <- parallel::mclapply(entries, check_entry, mc.cores = workers)
stopifnot(all(vapply(checks, identical, logical(1), TRUE)))
message("PASS: all ", length(entries), " published grids match R Bliss means and extrema.")
