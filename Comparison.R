# Optional application-local packages for hosts running multiple Shiny apps.
# Use only the library shipped with the application, never an upload path.
if (dir.exists("r-library")) .libPaths(c(normalizePath("r-library"), .libPaths()))

# Shared by Shiny and the stdio MCP. Keep the engine in fractional units.
comparison_models <- c("Bliss", "Loewe", "HSA")
figure_models <- c(comparison_models, "ZIP", "Consensus")

compare_models <- function(result, tolerance = 0) {
  stopifnot(is.numeric(tolerance), length(tolerance) == 1, is.finite(tolerance),
            tolerance >= 0, tolerance <= 100)
  use <- outer(result$conc_B > 0, result$conc_A > 0, "&")
  index <- which(use, arr.ind = TRUE)
  scores <- lapply(comparison_models, function(m) 100 * result[[m]]$scores[use])
  names(scores) <- comparison_models
  bounds <- max(tolerance, 1e-8) # ignore floating-point noise near zero
  low <- Reduce(pmin, scores)
  high <- Reduce(pmax, scores)
  conflict <- low < -bounds & high > bounds
  mask <- use
  mask[use] <- conflict
  wells <- data.frame(A = colnames(result$raw_inhibition)[index[, 2]],
                      B = rownames(result$raw_inhibition)[index[, 1]],
                      scores, Spread = high - low, Opposite = conflict,
                      Loewe_limited = result$Loewe$limited[use], row.names = NULL)
  summary <- do.call(rbind, lapply(names(scores), function(m) {
    x <- scores[[m]]
    data.frame(Model = m, Mean = mean(x), Min = min(x), Max = max(x),
               Positive = sum(x > bounds), Neutral = sum(abs(x) <= bounds),
               Negative = sum(x < -bounds))
  }))
  list(summary = summary, wells = wells[order(!conflict, low - high), ],
       mask = mask, tolerance = tolerance)
}

comparison_note <- function(cmp) {
  sprintf(paste("Bliss, Loewe and HSA give opposite signs in %d of %d combination wells",
                "at a ±%g point tolerance. %d wells have a boundary-limited Loewe estimate."),
          sum(cmp$mask), nrow(cmp$wells), cmp$tolerance, sum(cmp$wells$Loewe_limited))
}

figure_settings <- function(models = comparison_models, columns = 3, title = "",
                            palette = "blue-red", numbers = FALSE, highlight = TRUE,
                            flip_x = FALSE, flip_y = FALSE, panel_size = 3.5) {
  stopifnot(is.character(models), length(models) >= 2, !anyDuplicated(models),
            all(models %in% figure_models), is.numeric(columns), length(columns) == 1,
            columns %in% 1:3, is.character(title), length(title) == 1, !is.na(title),
            nchar(title) <= 120, is.character(palette), length(palette) == 1,
            palette %in% c("blue-red", "purple-green"),
            is.numeric(panel_size), length(panel_size) == 1, panel_size >= 3, panel_size <= 6)
  for (flag in list(numbers, highlight, flip_x, flip_y)) stopifnot(isTRUE(flag) || isFALSE(flag))
  list(models = models, columns = min(columns, length(models)), title = title,
       palette = palette, numbers = numbers, highlight = highlight,
       flip_x = flip_x, flip_y = flip_y, panel_size = panel_size)
}

# Shorten repeated decimal doses only on figure ticks. Never merge distinct
# labels or drop units unless the axis title already states the same unit.
figure_ticks <- function(labels, doses, title) {
  unit <- trimws(sub("^[+]?(?:[0-9]+\\.?[0-9]*|\\.[0-9]+)(?:[eE][+-]?[0-9]+)?", "", labels, perl = TRUE))
  if (length(unique(unit)) != 1 || tolower(unit[1]) %in% c("control", "ctrl", "untreated", "vehicle"))
    return(labels)
  suffix <- if (endsWith(title, paste0("(", unit[1], ")"))) "" else unit[1]
  compact <- paste0(sprintf("%.5g", doses), suffix)
  if (anyDuplicated(compact)) labels else compact
}

comparison_colours <- function(palette) {
  if (palette == "blue-red") c("#1955a4", "#be283d") else c("#742d86", "#007356")
}

comparison_figure <- function(res, cmp, opt) {
  labels <- get_condition_plot_labels(res)
  nr <- length(res$conc_B)
  nc <- length(res$conc_A)
  grid <- expand.grid(x = seq_len(nc), y = seq_len(nr))
  # expand.grid varies x first, unlike R's column-major matrix storage.
  positions <- cbind(grid$y, grid$x)
  grid$opposite <- cmp$mask[positions]
  panels <- paste(LETTERS[seq_along(opt$models)], opt$models, sep = "   ")
  data <- do.call(rbind, lapply(seq_along(panels), function(i) {
    data.frame(grid, panel = panels[i], points = 100 * res[[opt$models[i]]]$scores[positions])
  }))
  data$panel <- factor(data$panel, levels = panels)
  data$x <- factor(data$x, levels = if (opt$flip_x) rev(seq_len(nc)) else seq_len(nc))
  data$y <- factor(data$y, levels = if (opt$flip_y) rev(seq_len(nr)) else seq_len(nr))
  limit <- max(1, ceiling(max(abs(data$points))))
  colours <- comparison_colours(opt$palette)
  width <- opt$panel_size * opt$columns + 1.3
  height <- (opt$panel_size + .35) * ceiling(length(panels) / opt$columns) + 2
  wrap <- function(x) paste(strwrap(x, width = floor(width * 8)), collapse = "\n")
  ticks <- function(text, doses, axis) {
    labels <- figure_ticks(text, doses, axis)
    step <- max(1, ceiling(length(labels) / (opt$panel_size * 4)))
    hide <- (seq_along(labels) - 1) %% step != 0
    labels[hide & doses != 0 & seq_along(labels) != length(labels)] <- ""
    function(i) labels[as.integer(i)]
  }
  mark <- opt$highlight && any(cmp$mask)
  p <- ggplot2::ggplot(data, ggplot2::aes(x, y, fill = points)) +
    ggplot2::geom_tile(colour = "white", linewidth = .2) +
    ggplot2::facet_wrap(~panel, ncol = opt$columns) +
    ggplot2::scale_x_discrete(labels = ticks(colnames(res$raw_inhibition), res$conc_A, labels$axis_a), expand = c(0, 0)) +
    ggplot2::scale_y_discrete(labels = ticks(rownames(res$raw_inhibition), res$conc_B, labels$axis_b), expand = c(0, 0)) +
    ggplot2::scale_fill_gradient2(low = colours[1], mid = "white", high = colours[2],
      limits = c(-limit, limit), breaks = seq(-limit, limit, length.out = 5),
      guide = ggplot2::guide_colourbar(raster = FALSE, barwidth = grid::unit(min(width - 2, 4), "in"))) +
    ggplot2::labs(title = if (nzchar(opt$title)) wrap(opt$title) else NULL,
      x = wrap(labels$axis_a), y = paste(strwrap(labels$axis_b, width = floor(height * 9)), collapse = "\n"),
      fill = "Score (pp)", caption = if (mark) wrap(sprintf(
        "Outline = opposite signs across Bliss, Loewe and HSA (±%g pp).", cmp$tolerance)) else NULL) +
    ggplot2::theme_minimal(base_size = 10) +
    ggplot2::theme(panel.grid = ggplot2::element_blank(), legend.position = "bottom",
      axis.text.x = ggplot2::element_text(angle = 55, hjust = 1, size = 8),
      axis.text.y = ggplot2::element_text(size = 8), axis.text = ggplot2::element_text(colour = "#23374b"),
      strip.text = ggplot2::element_text(face = "bold", size = 11, hjust = 0),
      plot.title = ggplot2::element_text(face = "bold", size = 13),
      plot.caption = ggplot2::element_text(hjust = 0), plot.margin = ggplot2::margin(12, 14, 10, 12))
  if (mark) p <- p + ggplot2::geom_tile(data = data[data$opposite, ], fill = NA,
                                         width = .94, height = .94, colour = "#111827", linewidth = .55)
  if (opt$numbers && max(nc, nr) <= floor(opt$panel_size * 3)) {
    p <- p + ggplot2::geom_text(ggplot2::aes(label = sprintf("%.1f", points),
      colour = abs(points) > .65 * limit), size = min(3, 5.5 * opt$panel_size / max(nr, nc))) +
      ggplot2::scale_colour_manual(values = c("FALSE" = "#152434", "TRUE" = "white"), guide = "none")
  }
  list(plot = p, width = width, height = height)
}

write_figure <- function(figure, path, format) {
  switch(format,
    svg = svglite::svglite(path, width = figure$width, height = figure$height, fix_text_size = FALSE),
    pdf = grDevices::cairo_pdf(path, width = figure$width, height = figure$height),
    png = grDevices::png(path, width = figure$width, height = figure$height, units = "in", res = 144),
    stop("Unsupported figure format"))
  on.exit(grDevices::dev.off())
  print(figure$plot)
}

figure_uri <- function(figure) {
  path <- tempfile(fileext = ".svg")
  on.exit(unlink(path))
  write_figure(figure, path, "svg")
  encoded <- jsonlite::base64_enc(readBin(path, "raw", file.size(path)))
  paste0("data:image/svg+xml;base64,", gsub("\n", "", encoded, fixed = TRUE))
}
