# Report figures share the same analysed matrices as the heatmap and CSV.
single_agent_data <- function(res) {
  labels <- get_condition_plot_labels(res)
  series <- function(a) {
    dose <- if (a) res$conc_A else res$conc_B
    axis <- if (a) labels$axis_a else labels$axis_b
    pos <- if (a) cbind(res$zero_row, seq_along(dose)) else cbind(seq_along(dose), res$zero_col)
    dose_labels <- if (a) colnames(res$adjusted_inhibition) else rownames(res$adjusted_inhibition)
    par <- if (a) res$single_fit_A else res$single_fit_B
    adjusted <- res$adjusted_inhibition[pos]
    # For replicates, draw the single-agent curve of the mean adjusted data.
    predict <- if (is.null(par)) get_single_agent_curve(dose, adjusted, FALSE)$predict else
      function(x) predict_4pl(x, par)
    unit <- trimws(sub("^[0-9.+-]+([eE][+-]?[0-9]+)?", "", dose_labels[dose > 0]))
    if (length(unique(unit)) == 1 && nzchar(unit[1]) && !endsWith(axis, paste0("(", unit[1], ")")))
      axis <- paste0(axis, " (", unit[1], ")")
    header <- paste(if (a) "A" else "B", "·", axis)
    points <- data.frame(Agent = header, Dose = dose_labels, x = dose,
                         Original = 100 * res$original_inhibition[pos], Adjusted = 100 * adjusted,
                         Curve = 100 * predict(dose))
    if (res$replicate_count > 1) {
      stats <- res$replicate_statistics$Data$observed
      points$Lower <- 100 * stats$ci_lower[pos]
      points$Upper <- 100 * stats$ci_upper[pos]
    }
    points <- points[order(points$x), ]
    grid <- sort(unique(c(dose, seq(0, max(dose), length.out = 201))))
    curve <- data.frame(Agent = header, x = grid, y = 100 * predict(grid))
    mic <- if (a) res$FICI$mic_A else res$FICI$mic_B
    list(points = points, curve = curve, label = header,
         method = if (is.null(par)) "monotonic interpolation" else "4PL fit",
         endpoint = if (is.finite(mic)) dose_labels[which(dose == mic)[1]] else "not reached")
  }
  list(A = series(TRUE), B = series(FALSE))
}

single_agent_figure <- function(agents, endpoint) {
  points <- rbind(agents$A$points, agents$B$points)
  curves <- rbind(agents$A$curve, agents$B$curve)
  p <- ggplot2::ggplot(points, ggplot2::aes(x, Adjusted, colour = Agent)) +
    ggplot2::facet_wrap(~Agent, scales = "free_x", ncol = 2, labeller = ggplot2::label_wrap_gen(43)) +
    ggplot2::geom_hline(yintercept = 0, colour = "#b6c6d1") +
    ggplot2::geom_hline(yintercept = endpoint * 100, linetype = 2, colour = "#788da1") +
    ggplot2::geom_line(data = curves, ggplot2::aes(y = y), linewidth = .8) +
    ggplot2::scale_colour_manual(values = c("#096a90", "#ad4529"), guide = "none") +
    ggplot2::expand_limits(y = c(0, 100)) +
    ggplot2::labs(x = "Concentration", y = "Inhibition (%)") +
    ggplot2::theme_minimal(base_size = 11) +
    ggplot2::theme(strip.text = ggplot2::element_text(face = "bold", hjust = 0),
                   panel.grid.minor = ggplot2::element_blank(),
                   panel.spacing = grid::unit(8, "mm"), plot.margin = ggplot2::margin(12, 14, 8, 12))
  if ("Lower" %in% names(points))
    p <- p + ggplot2::geom_linerange(ggplot2::aes(ymin = Lower, ymax = Upper), linewidth = .9)
  p <- p + ggplot2::geom_point(shape = 21, fill = "white", size = 2.6, stroke = .95)
  list(plot = p, width = 10, height = 3.6)
}

# Orthographic projection. Each measured well is a vertex. Split each quad
# into two triangles and paint back to front, preserving the same diagonal
# when viewing the mesh from the opposite corner.
surface_mesh <- function(z, limits, reverse = FALSE) {
  nx <- ncol(z)
  ny <- nrow(z)
  cells <- expand.grid(i = seq_len(nx - 1), j = seq_len(ny - 1))
  i <- rep(cells$i, each = 6) + c(0, 1, 0, 1, 0, 1)
  j <- rep(cells$j, each = 6) + c(0, 0, 1, 1, 1, 0)
  u <- (i - 1) / (nx - 1)
  v <- (j - 1) / (ny - 1)
  if (reverse) {
    u <- 1 - u
    v <- 1 - v
  }
  height <- z[cbind(j, i)]
  mean3 <- function(x) colMeans(matrix(x, nrow = 3))
  depth <- mean3(u + v)
  data.frame(x = u - v, y = .43 * (u + v) + (height - limits[1]) / diff(limits),
             face = rep(rank(-depth, ties.method = "first"), each = 3),
             value = rep(mean3(height), each = 3))
}

surface_figure <- function(res, opt, response = FALSE, reverse = FALSE) {
  labels <- get_condition_plot_labels(res)
  scores <- lapply(opt$models, function(m) 100 * res[[m]][[if (response) "expected" else "scores"]])
  names(scores) <- opt$models
  if (response) {
    names(scores) <- paste(names(scores), "reference")
    scores <- c(list("Observed inhibition" = 100 * res$adjusted_inhibition), scores)
    limits <- range(0, 100, floor(min(unlist(scores))), ceiling(max(unlist(scores))))
  } else {
    limits <- c(-1, 1) * max(1, ceiling(max(abs(unlist(scores)))))
  }
  mesh <- do.call(rbind, lapply(names(scores), function(m) {
    z <- apply_plot_flips(scores[[m]], res$conc_A, res$conc_B, opt$flip_x, opt$flip_y)$mat
    data.frame(surface_mesh(z, limits, reverse), panel = m)
  }))
  mesh$panel <- factor(mesh$panel, levels = names(scores))
  ticks <- function(text, doses, axis, flip, side, name) {
    short <- figure_ticks(text, doses, axis)
    if (xor(flip, reverse)) short <- rev(short)
    ix <- unique(round(seq(1, length(short), length.out = 3)))
    t <- (ix - 1) / (length(short) - 1)
    data.frame(x = side * (.06 + .91 * t), y = .43 * t - .14,
               label = short[ix], angle = side * 23, axis = name)
  }
  side <- if (reverse) -1 else 1
  a <- ticks(colnames(res$raw_inhibition), res$conc_A, labels$axis_a, opt$flip_x, side, "A")
  b <- ticks(rownames(res$raw_inhibition), res$conc_B, labels$axis_b, opt$flip_y, -side, "B")
  # Stagger the two near-corner labels to avoid overlap for long doses.
  tick <- rbind(a, b)
  tick$x <- tick$x + sign(tick$x) * .025
  tick$align <- ifelse(tick$x > 0, 0, 1)
  z_ticks <- data.frame(y = c(.43, .93, 1.43), label = sprintf("%g", seq(limits[1], limits[2], length.out = 3)))
  keys <- data.frame(x = c(.62, -.62) * side, label = c("A", "B"))
  lines <- data.frame(x = c(-1, 0, -1, -1, 0, -1, 0), y = c(.43, 0, .43, .43, .86, 1.43, 1.86),
                      xend = c(0, 1, -1, 0, 1, 0, 1), yend = c(0, .43, 1.43, .86, .43, 1.86, 1.43))
  scale <- if (response) {
    ggplot2::scale_fill_gradientn(colours = c("#f4fbfa", "#91d6c6", "#258c9b", "#11365b"), limits = limits)
  } else {
    colours <- comparison_colours(opt$palette)
    ggplot2::scale_fill_gradient2(low = colours[1], mid = "white", high = colours[2], limits = limits,
                                  breaks = seq(limits[1], limits[2], length.out = 5))
  }
  columns <- if (response && length(scores) == 4) 2 else min(3, length(scores))
  p <- ggplot2::ggplot() +
    ggplot2::geom_segment(data = lines, ggplot2::aes(x, y, xend = xend, yend = yend),
                          colour = "#97adbf", linewidth = .35) +
    ggplot2::geom_text(data = z_ticks, ggplot2::aes(y = y, label = label), x = -1.06, hjust = 1, size = 2.7) +
    ggplot2::geom_polygon(data = mesh, ggplot2::aes(x, y, group = face, fill = value),
                          colour = "#425870", linewidth = if (max(dim(scores[[1]])) > 20) .05 else .17) +
    ggplot2::geom_text(data = tick, ggplot2::aes(x, y, label = label, angle = angle, hjust = align),
                       size = 2.6, colour = "#354d61") +
    ggplot2::geom_text(data = keys, ggplot2::aes(x = x, label = label), y = -.145, size = 3.4, fontface = "bold") +
    ggplot2::facet_wrap(~panel, ncol = columns) +
    ggplot2::coord_fixed(xlim = c(-1.44, 1.44), ylim = c(-.25, 1.95), expand = FALSE) +
    scale + ggplot2::guides(fill = ggplot2::guide_colourbar(raster = FALSE, barwidth = grid::unit(3, "in"))) +
    ggplot2::labs(fill = if (response) "Inhibition (%)" else "Score (pp)",
      caption = paste(strwrap(paste("A ·", labels$axis_a, "    /    B ·", labels$axis_b), width = columns * 42), collapse = "\n")) +
    ggplot2::theme_void(base_size = 11) +
    ggplot2::theme(strip.text = ggplot2::element_text(face = "bold", size = 12, colour = "#17314a"),
      legend.position = "bottom", legend.title = ggplot2::element_text(size = 10),
      legend.text = ggplot2::element_text(size = 9),
      plot.caption = ggplot2::element_text(hjust = .5, size = 10),
      plot.margin = ggplot2::margin(10, 8, 10, 8))
  list(plot = p, width = columns * 4, height = 3.32 * ceiling(length(scores) / columns) + 1.05)
}

# Dense meshes contain thousands of paths per panel. Bound the size of the
# offline document and keep the full numerical grid in the embedded CSV.
report_surface_uri <- function(res, opts, response, reverse) {
  figure <- surface_figure(res, opts, response, reverse)
  if (length(res$adjusted_inhibition) <= 600) return(figure_uri(figure))
  path <- tempfile(fileext = ".png")
  on.exit(unlink(path))
  write_figure(figure, path, "png")
  png <- jsonlite::base64_enc(readBin(path, "raw", file.size(path)))
  paste0("data:image/png;base64,", gsub("\n", "", png, fixed = TRUE))
}
