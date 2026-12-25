# Cross-check the extraction mathematics independently with the production R engine.
source("SynergyCalculations.R")
entries <- jsonlite::fromJSON("www/catalogue/records.json", simplifyVector = FALSE)
stopifnot(length(entries) == 416L)
index <- xml2::read_html("www/catalogue/index.html")
rows <- xml2::xml_find_all(index, "//table[@class='results']/tbody/tr")
ids <- sub("\\.html$", "", xml2::xml_attr(xml2::xml_find_first(rows, "./td[1]/a"), "href"))
smoothness <- setNames(as.numeric(xml2::xml_attr(
  xml2::xml_find_first(rows, "./td[contains(@class,'smoothness')]"), "data-value")), ids)
stopifnot(length(ids) == length(entries), !anyDuplicated(ids), all(is.finite(smoothness)))
check_entry <- function(r) {
  path <- file.path("www/catalogue/matrices", paste0(r$id, ".csv"))
  x <- read.csv(path, row.names = 1, check.names = FALSE, fileEncoding = "UTF-8")
  stopifnot(nrow(x) == r$rows, ncol(x) == r$cols, all(is.finite(as.matrix(x))))
  kind <- if (r$kind == "viability") "viability" else "inhibition_percent"
  # Independent check from measured values, including the zero-dose axes.
  z <- as.matrix(x)
  variation <- sum(abs(diff(z))) + sum(abs(diff(t(z))))
  net <- sum(abs(z[1,] - z[nrow(z),])) + sum(abs(z[,1] - z[,ncol(z)]))
  expected <- if (variation == 0) 100 else 100 * net / variation
  stopifnot(abs(smoothness[[r$id]] - expected) < 1e-8)
  if (r$kind == "growth") {
    stopifnot(r$study == "wildenhain", is.null(r$score), is.null(r$low), is.null(r$high),
              nzchar(r$axes), r$label == "Growth only")
    return(TRUE)
  }
  stopifnot(all(diff(extract_concentration(colnames(x))) > 0),
            all(diff(extract_concentration(rownames(x))) > 0))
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
message("PASS: all ", length(entries), " grids match R smoothness, with Bliss checked for all 396 dose maps.")
