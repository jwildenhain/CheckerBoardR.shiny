#
# Make3DPlotFunctions.R
# Modern, publication-quality visualization system using ggplot2 and plotly.
# Implements Nature, Science, The Economist, and Financial Times design presets.
#

library(ggplot2)
library(plotly)
library(RColorBrewer)

get_condition_plot_labels <- function(data_list) {
  condition_a <- if (!is.null(data_list$condition_A) && nzchar(data_list$condition_A)) data_list$condition_A else "Drug A"
  condition_b <- if (!is.null(data_list$condition_B) && nzchar(data_list$condition_B)) data_list$condition_B else "Drug B"
  axis_a <- if (!is.null(data_list$axis_label_A) && nzchar(data_list$axis_label_A)) data_list$axis_label_A else paste(condition_a, "Concentration")
  axis_b <- if (!is.null(data_list$axis_label_B) && nzchar(data_list$axis_label_B)) data_list$axis_label_B else paste(condition_b, "Concentration")
  list(a = condition_a, b = condition_b, axis_a = axis_a, axis_b = axis_b)
}
# Helper to reactively flip x, y, and z dimensions of matrices for custom views
apply_plot_flips <- function(mat, conc_A, conc_B, flip_x = FALSE, flip_y = FALSE, flip_z = FALSE) {
  if (flip_x) {
    # Reverse columns
    mat <- mat[, ncol(mat):1, drop = FALSE]
    conc_A <- rev(conc_A)
  }
  if (flip_y) {
    # Reverse rows
    mat <- mat[nrow(mat):1, , drop = FALSE]
    conc_B <- rev(conc_B)
  }
  if (flip_z) {
    # Negate scores
    mat <- mat * -1
  }
  return(list(mat = mat, conc_A = conc_A, conc_B = conc_B))
}

# Custom publication theme mappings
get_theme_palette <- function(theme_preset = "Nature", is_divergent = TRUE) {
  # Handle NULL or length-zero parameters safely
  if (is.null(theme_preset) || length(theme_preset) == 0 || theme_preset == "") {
    theme_preset <- "Nature"
  }
  
  # Determine distinctive typography family for each style guide
  font_family <- "sans"
  if (theme_preset == "Nature") {
    font_family <- "Arial"
  } else if (theme_preset == "Science") {
    font_family <- "Helvetica"
  } else if (theme_preset == "The Economist") {
    font_family <- "Trebuchet MS"
  } else if (theme_preset == "Financial Times") {
    font_family <- "Georgia"
  }
  
  # Returns: list(theme, colors, family)
  # Theme preset configuration
  if (theme_preset == "Nature") {
    # Nature: clean, monochrome-leaning, black and grey text, rose-red/royal-blue accents
    theme_obj <- theme_bw() + theme(
      text = element_text(family = font_family, color = "#111827"),
      plot.title = element_text(size = 14, face = "bold", hjust = 0.5),
      axis.title = element_text(size = 11, face = "bold"),
      axis.text = element_text(size = 9),
      panel.grid.major = element_line(color = "#f3f4f6"),
      panel.grid.minor = element_blank(),
      panel.border = element_rect(color = "#e5e7eb", fill = NA, linewidth = 1)
    )
    if (is_divergent) {
      colors <- c(low = "#2563eb", mid = "#ffffff", high = "#e11d48") # Blue -> White -> Rose
    } else {
      colors <- colorRampPalette(brewer.pal(9, "YlOrRd"))(128)
    }
  } else if (theme_preset == "Science") {
    # Science: pure white, clean serif/sans typography, high contrast, warm green/red accents
    theme_obj <- theme_classic() + theme(
      text = element_text(family = font_family, color = "#000000"),
      plot.title = element_text(size = 14, face = "bold", hjust = 0.5),
      axis.title = element_text(size = 11, face = "bold"),
      axis.text = element_text(size = 9),
      axis.line = element_line(color = "#000000", linewidth = 0.8)
    )
    if (is_divergent) {
      colors <- c(low = "#059669", mid = "#ffffff", high = "#dc2626") # Green -> White -> Red
    } else {
      colors <- colorRampPalette(c("#440154", "#3b528b", "#21908c", "#5dc963", "#fde725"))(128)
    }
  } else if (theme_preset == "The Economist") {
    # The Economist: light-blue background, bold sans-serif, white gridlines, distinctive red banner accent
    theme_obj <- theme_minimal() + theme(
      text = element_text(family = font_family, color = "#0f172a"),
      plot.title = element_text(size = 14, face = "bold", hjust = 0.5, color = "#075985"),
      axis.title = element_text(size = 11, face = "bold"),
      axis.text = element_text(size = 9),
      panel.background = element_rect(fill = "#e4eef2", color = NA),
      plot.background = element_rect(fill = "#e4eef2", color = NA),
      panel.grid.major = element_line(color = "#ffffff", linewidth = 1.2),
      panel.grid.minor = element_blank()
    )
    if (is_divergent) {
      colors <- c(low = "#0369a1", mid = "#ffffff", high = "#be123c") # Blue -> White -> Red
    } else {
      colors <- colorRampPalette(c("#e4eef2", "#0369a1", "#0284c7"))(128)
    }
  } else if (theme_preset == "Financial Times") {
    # Financial Times: signature warm salmon paper background, dark blue/red palette
    theme_obj <- theme_minimal() + theme(
      text = element_text(family = font_family, color = "#262626"),
      plot.title = element_text(size = 14, face = "bold", hjust = 0.5, color = "#1a1a1a"),
      axis.title = element_text(size = 11, face = "bold", color = "#333333"),
      axis.text = element_text(size = 9, color = "#404040"),
      panel.background = element_rect(fill = "#fff1e5", color = NA),
      plot.background = element_rect(fill = "#fff1e5", color = NA),
      panel.grid.major = element_line(color = "#e6d9ce", linewidth = 0.8),
      panel.grid.minor = element_blank()
    )
    if (is_divergent) {
      colors <- c(low = "#0f172a", mid = "#ffffff", high = "#991b1b") # Dark Slate -> White -> Crimson
    } else {
      colors <- colorRampPalette(c("#fff1e5", "#991b1b"))(128)
    }
  }
  
  return(list(theme = theme_obj, colors = colors, family = font_family))
}

ggplot_synergy_heatmap <- function(data_list, model_name = "Bliss", orientation = "synergism", theme_preset = "Nature", title = "", flip_x = FALSE, flip_y = FALSE, flip_z = FALSE, value_type = "score", uncertainty_display = "none") {
  condition_labels <- get_condition_plot_labels(data_list)
  selected <- select_analysis_matrix(data_list, model_name, value_type)
  mat <- selected$matrix
  cTitle <- selected$title
  is_div <- selected$divergent
  uncertainty <- selected$statistics
  
  conc_A <- data_list$conc_A
  conc_B <- data_list$conc_B
  
  # Apply reactive flips
  flipped <- apply_plot_flips(mat, conc_A, conc_B, flip_x, flip_y, flip_z)
  mat <- flipped$mat
  
  # Melt the matrix for ggplot
  df <- as.data.frame(mat)
  df$DrugB <- rownames(df)
  df_long <- reshape(df, direction = "long", varying = list(1:(ncol(df)-1)), 
                     v.names = "Score", timevar = "DrugA", 
                     times = colnames(df)[1:(ncol(df)-1)], idvar = "DrugB")
  
  # Ensure factors/numeric sorting
  df_long$DrugA_num <- extract_concentration(df_long$DrugA)
  df_long$DrugB_num <- extract_concentration(df_long$DrugB)
  
  df_long$DrugA <- factor(df_long$DrugA, levels = unique(colnames(mat)))
  df_long$DrugB <- factor(df_long$DrugB, levels = unique(rownames(mat)))

  uncertainty_display <- if (is.null(uncertainty_display)) "none" else uncertainty_display
  df_long$Label <- ifelse(abs(df_long$Score) < 0.1, sprintf("%.3f", df_long$Score), sprintf("%.2f", df_long$Score))
  if (!is.null(uncertainty) && uncertainty_display %in% c("sem", "ci")) {
    stat_flipped <- lapply(uncertainty, function(x) apply_plot_flips(x, data_list$conc_A, data_list$conc_B, flip_x, flip_y, FALSE)$mat)
    if (uncertainty_display == "sem") {
      df_long$Label <- paste0(df_long$Label, "\n±", sprintf("%.3f", as.vector(t(stat_flipped$sem))))
    } else {
      df_long$Label <- paste0(df_long$Label, "\n[", sprintf("%.3f", as.vector(t(stat_flipped$ci_lower))), ", ",
                              sprintf("%.3f", as.vector(t(stat_flipped$ci_upper))), "]")
    }
  }
  
  # Safety guards for parameters
  if (is.null(title) || length(title) == 0 || title == "") {
    title_text <- paste(cTitle, "map")
  } else {
    title_text <- title
  }
  
  if (is.null(theme_preset) || length(theme_preset) == 0 || theme_preset == "") {
    theme_preset <- "Nature"
  }
  
  if (is.null(orientation) || length(orientation) == 0 || orientation == "") {
    orientation <- "synergism"
  }
  
  theme_cfg <- get_theme_palette(theme_preset, is_divergent = is_div)
  
  # Formatting parameters for Z axis/fill scale if flipped
  scale_formatter <- if (flip_z) abs else identity
  fill_label <- if (flip_z) paste(cTitle, "(Inverted)") else cTitle
  df_long$DisplayScore <- if (flip_z) abs(df_long$Score) else df_long$Score

  # Construct plot
  p <- ggplot(df_long, aes(x = DrugA, y = DrugB, fill = Score)) +
    geom_tile(color = "#ffffff", linewidth = 0.5) +
    geom_text(aes(label = Label), color = "#1e293b", size = if (uncertainty_display == "ci") 2.15 else 3, fontface = "bold") +
    labs(
      title = title_text,
      x = condition_labels$axis_a,
      y = condition_labels$axis_b,
      fill = fill_label
    ) +
    theme_cfg$theme
  
  # Apply color scale
  if (is_div) {
    # If looking at Antagonism, we reverse the color scaling direction
    if (orientation == "antagonism") {
      p <- p + scale_fill_gradient2(
        low = theme_cfg$colors["high"], 
        mid = theme_cfg$colors["mid"], 
        high = theme_cfg$colors["low"], 
        midpoint = 0,
        labels = scale_formatter
      )
    } else {
      p <- p + scale_fill_gradient2(
        low = theme_cfg$colors["low"], 
        mid = theme_cfg$colors["mid"], 
        high = theme_cfg$colors["high"], 
        midpoint = 0,
        labels = scale_formatter
      )
    }
  } else {
    p <- p + scale_fill_gradientn(colors = theme_cfg$colors, labels = scale_formatter)
  }
  
  return(p)
}

# Redesigned 1D Single-Agent Fit curves side-by-side
ggplot_single_agent_fits <- function(data_list, theme_preset = "Nature") {
  condition_labels <- get_condition_plot_labels(data_list)
  conc_A <- data_list$conc_A
  resp_A <- data_list$raw_inhibition[data_list$zero_row, ]
  par_A <- data_list$single_fit_A
  
  conc_B <- data_list$conc_B
  resp_B <- data_list$raw_inhibition[, data_list$zero_col]
  par_B <- data_list$single_fit_B
  
  # Grid sequence for smooth fitted line plotting
  grid_A <- seq(0, max(conc_A), length.out = 100)
  grid_B <- seq(0, max(conc_B), length.out = 100)
  
  fit_y_A <- if (!is.null(par_A)) predict_4pl(grid_A, par_A) else approx(x = conc_A, y = resp_A, xout = grid_A, rule = 2)$y
  fit_y_B <- if (!is.null(par_B)) predict_4pl(grid_B, par_B) else approx(x = conc_B, y = resp_B, xout = grid_B, rule = 2)$y
  
  df_pts_A <- data.frame(Concentration = conc_A, Inhibition = resp_A, Agent = condition_labels$a)
  df_fit_A <- data.frame(Concentration = grid_A, Inhibition = fit_y_A, Agent = condition_labels$a)
  
  df_pts_B <- data.frame(Concentration = conc_B, Inhibition = resp_B, Agent = condition_labels$b)
  df_fit_B <- data.frame(Concentration = grid_B, Inhibition = fit_y_B, Agent = condition_labels$b)
  
  df_pts <- rbind(df_pts_A, df_pts_B)
  df_fit <- rbind(df_fit_A, df_fit_B)
  
  theme_cfg <- get_theme_palette(theme_preset, is_divergent = FALSE)
  
  p <- ggplot() +
    geom_line(data = df_fit, aes(x = Concentration, y = Inhibition, color = Agent), linewidth = 1.2) +
    geom_point(data = df_pts, aes(x = Concentration, y = Inhibition, fill = Agent), shape = 21, size = 3, color = "#000000", stroke = 0.8) +
    facet_wrap(~Agent, scales = "free_x") +
    labs(
      title = "Single-Agent Dose-Response Fitted Curves",
      x = "Concentration",
      y = "Inhibition"
    ) +
    scale_color_manual(values = setNames(c("#2563eb", "#dc2626"), c(condition_labels$a, condition_labels$b))) +
    scale_fill_manual(values = setNames(c("#3b82f6", "#ef4444"), c(condition_labels$a, condition_labels$b))) +
    theme_cfg$theme +
    theme(legend.position = "none")
  
  return(p)
}

plotly_synergy_surface <- function(data_list, model_name = "Bliss", theme_preset = "Nature", camera_theta = 45, camera_phi = 30, camera_zoom = 1.8, flip_x = FALSE, flip_y = FALSE, flip_z = FALSE, value_type = "score") {
  condition_labels <- get_condition_plot_labels(data_list)
  selected <- select_analysis_matrix(data_list, model_name, value_type)
  mat <- selected$matrix
  cTitle <- selected$title
  is_div <- selected$divergent
  
  conc_A <- data_list$conc_A
  conc_B <- data_list$conc_B
  
  # Apply reactive flips
  flipped <- apply_plot_flips(mat, conc_A, conc_B, flip_x, flip_y, flip_z)
  mat <- flipped$mat
  conc_A <- flipped$conc_A
  conc_B <- flipped$conc_B
  
  # Pull the exact same theme preset configuration as 2D/1D ggplot
  theme_cfg <- get_theme_palette(theme_preset, is_divergent = is_div)
  
  # Set background and text styling
  bg_color <- "#ffffff"
  text_color <- "#111827"
  grid_color <- "#f3f4f6"
  
  if (theme_preset == "The Economist") {
    bg_color <- "#e4eef2"
    grid_color <- "#ffffff"
    text_color <- "#0f172a"
  } else if (theme_preset == "Financial Times") {
    bg_color <- "#fff1e5"
    grid_color <- "#e6d9ce"
    text_color <- "#262626"
  }
  
  # Build Plotly custom colorscale from the active publication theme palette
  if (is_div) {
    colorscale_choice <- list(
      list(0.0, theme_cfg$colors["low"]),
      list(0.5, theme_cfg$colors["mid"]),
      list(1.0, theme_cfg$colors["high"])
    )
  } else {
    # Non-divergent scale
    colorscale_choice <- list(
      list(0.0, theme_cfg$colors[1]),
      list(0.25, theme_cfg$colors[32]),
      list(0.5, theme_cfg$colors[64]),
      list(0.75, theme_cfg$colors[96]),
      list(1.0, theme_cfg$colors[128])
    )
  }
  
  # Generate absolute hover labels to keep numbers positive even when physically inverted
  hover_text <- matrix("", nrow = nrow(mat), ncol = ncol(mat))
  for (i in 1:nrow(mat)) {
    for (j in 1:ncol(mat)) {
      orig_val <- mat[i, j]
      if (flip_z) orig_val <- -orig_val # Reverse negation back to positive for labeling
      hover_text[i, j] <- sprintf(
        "%s: %s<br>%s: %s<br>%s: %.2f",
        condition_labels$a,
        colnames(mat)[j], condition_labels$b, rownames(mat)[i], cTitle, orig_val
      )
    }
  }
  
  # Convert azimuth (theta) and elevation (phi) to spherical Cartesian eye coordinates for Plotly
  theta_rad <- camera_theta * pi / 180
  phi_rad <- camera_phi * pi / 180
  
  eye_x <- camera_zoom * cos(phi_rad) * sin(theta_rad)
  eye_y <- camera_zoom * cos(phi_rad) * cos(theta_rad)
  eye_z <- camera_zoom * sin(phi_rad)
  
  # Dynamically construct z-axis configuration to display positive labels on invert
  zaxis_config <- list(title = cTitle, gridcolor = grid_color, backgroundcolor = bg_color, showbackground = TRUE)
  if (flip_z) {
    z_min <- min(mat, na.rm = TRUE)
    z_max <- max(mat, na.rm = TRUE)
    ticks <- pretty(c(z_min, z_max), n = 5)
    ticks <- ticks[ticks >= z_min & ticks <= z_max]
    if (length(ticks) > 0) {
      zaxis_config$tickmode <- "array"
      zaxis_config$tickvals <- ticks
      zaxis_config$ticktext <- as.character(abs(ticks))
    }
    zaxis_config$title <- paste(cTitle, "(Inverted - Positive Effect)")
  }

  p <- plot_ly(
    x = 1:ncol(mat), 
    y = 1:nrow(mat), 
    z = ~mat, 
    type = "surface", 
    colorscale = colorscale_choice,
    text = hover_text,
    hoverinfo = "text"
  ) %>%
    layout(
      title = list(
        text = paste("3D Surface -", cTitle),
        font = list(family = "sans", size = 16, color = text_color, weight = "bold")
      ),
      scene = list(
        camera = list(eye = list(x = eye_x, y = eye_y, z = eye_z)),
        xaxis = list(
          title = condition_labels$axis_a,
          gridcolor = grid_color, 
          backgroundcolor = bg_color, 
          showbackground = TRUE,
          tickmode = "array",
          tickvals = 1:ncol(mat),
          ticktext = colnames(mat)
        ),
        yaxis = list(
          title = condition_labels$axis_b,
          gridcolor = grid_color, 
          backgroundcolor = bg_color, 
          showbackground = TRUE,
          tickmode = "array",
          tickvals = 1:nrow(mat),
          ticktext = rownames(mat)
        ),
        zaxis = zaxis_config
      ),
      paper_bgcolor = bg_color,
      plot_bgcolor = bg_color
    )
  
  return(p)
}

synergy_barometer_data <- function(data_list, row_index, column_index) {
  row_index <- as.integer(row_index)
  column_index <- as.integer(column_index)
  stopifnot(row_index >= 1, row_index <= nrow(data_list$adjusted_inhibition),
            column_index >= 1, column_index <= ncol(data_list$adjusted_inhibition))
  observed <- data_list$adjusted_inhibition[row_index, column_index]
  models <- c("HSA", "Bliss", "Loewe", "ZIP", "Consensus")
  reference <- vapply(models, function(model) data_list[[model]]$expected[row_index, column_index], numeric(1))
  data.frame(
    Model = factor(models, levels = rev(models)),
    Reference = reference,
    Observed = observed,
    Delta = observed - reference,
    stringsAsFactors = FALSE
  )
}

ggplot_synergy_barometer <- function(data_list, row_index, column_index, theme_preset = "Nature") {
  condition_labels <- get_condition_plot_labels(data_list)
  df <- synergy_barometer_data(data_list, row_index, column_index)
  theme_cfg <- get_theme_palette(theme_preset, is_divergent = TRUE)
  dose_a <- colnames(data_list$adjusted_inhibition)[as.integer(column_index)]
  dose_b <- rownames(data_list$adjusted_inhibition)[as.integer(row_index)]
  ggplot(df, aes(y = Model)) +
    geom_segment(aes(x = Reference, xend = Observed, yend = Model, color = Delta), linewidth = 2) +
    geom_point(aes(x = Reference), shape = 21, fill = "white", color = "#334155", size = 4, stroke = 1.1) +
    geom_point(aes(x = Observed), shape = 18, color = "#111827", size = 4) +
    scale_color_gradient2(low = theme_cfg$colors["low"], mid = theme_cfg$colors["mid"],
                          high = theme_cfg$colors["high"], midpoint = 0) +
    labs(title = paste0("Synergy barometer: ", condition_labels$a, " ", dose_a, ", ", condition_labels$b, " ", dose_b),
         subtitle = "Circle = reference effect; diamond = observed inhibition",
         x = "Fractional inhibition", y = NULL, color = "Observed − reference") +
    theme_cfg$theme
}

ggplot_isobologram <- function(data_list, theme_preset = "Nature", title = "", flip_x = FALSE, flip_y = FALSE) {
  condition_labels <- get_condition_plot_labels(data_list)
  theme_cfg <- get_theme_palette(theme_preset, is_divergent = FALSE)
  inh <- data_list$adjusted_inhibition
  conc_a <- extract_concentration(colnames(inh))
  conc_b <- extract_concentration(rownames(inh))

  endpoint <- if (!is.null(data_list$FICI$endpoint) && is.finite(data_list$FICI$endpoint)) {
    data_list$FICI$endpoint
  } else {
    0.9
  }
  endpoint_pct <- round(100 * endpoint, 1)

  grid <- expand.grid(row = seq_len(nrow(inh)), col = seq_len(ncol(inh)))
  grid$ConcA <- conc_a[grid$col]
  grid$ConcB <- conc_b[grid$row]
  grid$Inhibition <- as.numeric(inh)
  grid$Reached <- grid$Inhibition >= endpoint
  grid$Status <- ifelse(grid$Reached,
                        paste0("≥ ", endpoint_pct, "% inhibition"),
                        paste0("< ", endpoint_pct, "% inhibition"))

  # Reference additivity anchors: prefer FICI endpoint MICs, fall back to fitted EC50s
  ref_a <- if (!is.null(data_list$FICI$mic_A) && is.finite(data_list$FICI$mic_A)) data_list$FICI$mic_A else NA_real_
  ref_b <- if (!is.null(data_list$FICI$mic_B) && is.finite(data_list$FICI$mic_B)) data_list$FICI$mic_B else NA_real_
  anchor_label <- sprintf("Additivity line (MIC at %s%%)", endpoint_pct)
  if (!is.finite(ref_a) || !is.finite(ref_b)) {
    if (!is.null(data_list$single_fit_A) && !is.null(data_list$single_fit_B) &&
        is.finite(data_list$single_fit_A[3]) && is.finite(data_list$single_fit_B[3])) {
      ref_a <- data_list$single_fit_A[3]
      ref_b <- data_list$single_fit_B[3]
      anchor_label <- "Additivity line (4PL EC50)"
    }
  }

  plot_title <- if (!is.null(title) && nzchar(trimws(title))) {
    title
  } else {
    paste0(condition_labels$a, " × ", condition_labels$b, " Isobologram (", endpoint_pct, "% endpoint)")
  }

  subtitle_parts <- c()
  if (!is.null(data_list$FICI) && is.finite(data_list$FICI$minimum)) {
    subtitle_parts <- c(subtitle_parts, sprintf("Min FICI = %.3f (%s)", data_list$FICI$minimum, data_list$FICI$interpretation))
  } else {
    subtitle_parts <- c(subtitle_parts, sprintf("Min FICI not calculable at %s%% endpoint", endpoint_pct))
  }
  if (is.finite(ref_a) && is.finite(ref_b)) {
    subtitle_parts <- c(subtitle_parts, sprintf("%s: %s = %.4g, %s = %.4g", anchor_label, condition_labels$a, ref_a, condition_labels$b, ref_b))
  }

  p <- ggplot(grid, aes(x = ConcA, y = ConcB))

  if (is.finite(ref_a) && is.finite(ref_b) && ref_a > 0 && ref_b > 0) {
    syn_poly <- data.frame(ConcA = c(0, ref_a, 0), ConcB = c(0, 0, ref_b))
    add_line <- data.frame(x = 0, y = ref_b, xend = ref_a, yend = 0)
    p <- p +
      geom_polygon(data = syn_poly, aes(x = ConcA, y = ConcB), fill = "#0ea5e9", alpha = 0.08, inherit.aes = FALSE) +
      geom_segment(data = add_line, aes(x = x, y = y, xend = xend, yend = yend),
                   linetype = "dashed", color = "#0f172a", linewidth = 0.9, inherit.aes = FALSE)
  }

  # Draw interpolated observed inhibition contour(s) when grid spans the endpoint
  z_range <- range(grid$Inhibition, na.rm = TRUE)
  if (length(unique(conc_a)) >= 2 && length(unique(conc_b)) >= 2 &&
      is.finite(z_range[1]) && is.finite(z_range[2]) && z_range[1] < z_range[2]) {
    if (endpoint > z_range[1] && endpoint < z_range[2]) {
      p <- p + geom_contour(aes(z = Inhibition), breaks = endpoint, color = "#dc2626", linewidth = 1.1)
    }
    if (abs(endpoint - 0.5) > 0.05 && 0.5 > z_range[1] && 0.5 < z_range[2]) {
      p <- p + geom_contour(aes(z = Inhibition), breaks = 0.5, color = "#64748b", linetype = "dotted", linewidth = 0.8)
    }
  }

  p <- p +
    geom_point(aes(fill = Status), shape = 21, size = 3.2, color = "#0f172a", stroke = 0.6, alpha = 0.9) +
    scale_fill_manual(
      values = setNames(c("#e11d48", "#e2e8f0"),
                        c(paste0("≥ ", endpoint_pct, "% inhibition"), paste0("< ", endpoint_pct, "% inhibition")))
    )

  # Highlight minimum FICI combination well if finite
  if (!is.null(data_list$FICI$index) && is.finite(data_list$FICI$minimum)) {
    fici_mat <- data_list$FICI$index
    min_pos <- which(abs(fici_mat - data_list$FICI$minimum) < 1e-12, arr.ind = TRUE)
    if (nrow(min_pos) >= 1) {
      best_df <- data.frame(
        ConcA = conc_a[min_pos[1, 2]],
        ConcB = conc_b[min_pos[1, 1]],
        Label = sprintf("Min FICI = %.2f", data_list$FICI$minimum)
      )
      p <- p +
        geom_point(data = best_df, aes(x = ConcA, y = ConcB), shape = 23, size = 5,
                   fill = "#f59e0b", color = "#0f172a", stroke = 1.1, inherit.aes = FALSE) +
        geom_text(data = best_df, aes(x = ConcA, y = ConcB, label = Label),
                  nudge_y = 0.06 * max(conc_b, na.rm = TRUE), fontface = "bold", size = 3.5,
                  color = "#0f172a", inherit.aes = FALSE)
    }
  }

  if (flip_x) p <- p + scale_x_reverse()
  if (flip_y) p <- p + scale_y_reverse()

  subtitle_text <- paste(strwrap(paste(subtitle_parts, collapse = "  ·  "), width = 72), collapse = "\n")

  p +
    labs(
      title = plot_title,
      subtitle = subtitle_text,
      x = condition_labels$axis_a,
      y = condition_labels$axis_b,
      fill = "Well response",
      caption = "Dashed line: Loewe additivity (shaded below = synergy zone). Solid red contour: FICI endpoint; dotted: 50% inhibition."
    ) +
    theme_cfg$theme +
    theme(
      legend.position = "bottom",
      plot.subtitle = element_text(size = 9.5, hjust = 0.5, color = "#475569"),
      plot.caption = element_text(size = 8.5, hjust = 0.5, color = "#64748b")
    )
}

# Keep legacy Base R compatibility signatures so that downloads and simple modes don't crash
myImagePlotReverse <- function(x, ...) {
  # Draw a high-quality base image plot fallback
  min_val <- min(x, na.rm = TRUE)
  max_val <- max(x, na.rm = TRUE)
  yLabels <- rownames(x)
  xLabels <- colnames(x)
  
  layout(matrix(c(1, 2), 2, 1), heights = c(4, 1))
  ColorRamp <- colorRampPalette(brewer.pal(9, "YlOrRd"))(128)
  
  # Reverse Y axis
  reverse <- nrow(x):1
  yLabels <- yLabels[reverse]
  x <- x[reverse, ]
  
  par(mar = c(4, 5, 3, 2))
  image(1:ncol(x), 1:nrow(x), t(x), col = ColorRamp, axes = FALSE, xlab = "", ylab = "")
  axis(1, at = 1:ncol(x), labels = xLabels)
  axis(2, at = 1:nrow(x), labels = yLabels, las = 1)
  
  ColorLevels <- seq(min_val, max_val, length.out = length(ColorRamp))
  par(mar = c(3, 5, 1, 2))
  image(ColorLevels, 1, matrix(ColorLevels, length(ColorLevels), 1), col = ColorRamp, yaxt = "n", xlab = "Synergy Intensity")
  
  layout(1)
  return(max_val)
}

raw_plot <- function(data_list, model_name = "Bliss", theme_preset = "Nature", theta = -60, phi = 30, flip_x = FALSE, flip_y = FALSE, flip_z = FALSE, value_type = "score", ...) {
  condition_labels <- get_condition_plot_labels(data_list)
  # Standard beautiful 3D persp plot fallback
  # Save original par settings and restore on exit to prevent leaking styling to other plots
  old_par <- par(no.readonly = TRUE)
  on.exit(par(old_par))
  
  selected <- select_analysis_matrix(data_list, model_name, value_type)
  mat <- selected$matrix
  cTitle <- selected$title
  is_div <- selected$divergent

  # Load theme preset configuration for background colors and font families
  theme_cfg <- get_theme_palette(theme_preset, is_divergent = is_div)
  
  # Determine background color based on the selected publication theme preset
  bg_color <- "#ffffff"
  if (theme_preset == "The Economist") {
    bg_color <- "#e4eef2"
  } else if (theme_preset == "Financial Times") {
    bg_color <- "#fff1e5"
  }
  par(family = "sans", bg = bg_color)
  
  conc_A <- data_list$conc_A
  conc_B <- data_list$conc_B
  
  # Apply reactive flips
  flipped <- apply_plot_flips(mat, conc_A, conc_B, flip_x, flip_y, flip_z)
  mat_flipped <- flipped$mat
  
  # Transpose so that rows of mat_flipped (Drug A) maps to x-axis, and columns (Drug B) to y-axis of persp
  z_t <- t(mat_flipped)
  
  # persp expects strictly increasing x and y coords. We use the indices 1:nrow(z_t) and 1:ncol(z_t)
  x_coords <- 1:nrow(z_t)
  y_coords <- 1:ncol(z_t)
  
  # Revert to legacy color ramp from user's papers (Blue -> Green -> Red/Yellow gradient)
  ColorRamp <- rgb(seq(0, 1, length = 256),
                   seq(0, 1, length = 256),
                   seq(1, 0, length = 256))
  
  nbcol <- length(ColorRamp)
  
  zfacet <- z_t[-1, -1] + z_t[-1, -ncol(z_t)] + z_t[-nrow(z_t), -1] + z_t[-nrow(z_t), -ncol(z_t)]
  
  # Robust custom color scaling to prevent NA levels or cut() failures on identical ranges/negative values
  min_z <- min(zfacet, na.rm = TRUE)
  max_z <- max(zfacet, na.rm = TRUE)
  if (is.na(min_z) || is.na(max_z) || min_z == max_z) {
    facetcol <- rep(1, length(zfacet))
  } else {
    facetcol <- round((zfacet - min_z) / (max_z - min_z) * (nbcol - 1)) + 1
    facetcol[facetcol < 1] <- 1
    facetcol[facetcol > nbcol] <- nbcol
    facetcol[is.na(facetcol)] <- 1
  }
  
  zlab_text <- if (flip_z) paste(cTitle, "(Inverted)") else cTitle
  
  # Format axis labels to indicate if they have been flipped in the perspective
  xlab_text <- if (flip_x) paste(condition_labels$axis_a, "(Flipped)") else condition_labels$axis_a
  ylab_text <- if (flip_y) paste(condition_labels$axis_b, "(Flipped)") else condition_labels$axis_b
  
  # Find strictly formatted bounds for 3D coordinates
  z_min_val <- min(z_t, na.rm = TRUE)
  z_max_val <- max(z_t, na.rm = TRUE)
  if (z_min_val == z_max_val) z_max_val <- z_min_val + 1.0

  # Use balanced margins so projected axis labels never clip or overlap the surface
  par(mar = c(4.2, 4.0, 2.4, 3.6))

  # Call persp with axes = FALSE and box = TRUE to draw the 3D frame box cleanly
  p_mat <- persp(x_coords, y_coords, z_t, col = ColorRamp[facetcol], phi = phi, theta = theta,
                 d = 3, r = 2.4, shade = 0.1, expand = 0.56,
                 xlab = "", ylab = "", zlab = "", axes = FALSE, box = TRUE,
                 main = paste0(condition_labels$a, " × ", condition_labels$b, " — ", cTitle),
                 cex.main = 1.05, font.main = 2)

  # Screen-space span for angle-invariant label offsets
  usr <- par("usr")
  span_x <- usr[2] - usr[1]
  span_y <- usr[4] - usr[3]
  span <- min(span_x, span_y)

  # Helper to normalize a 2D vector safely
  unit_vec <- function(dx, dy) {
    len <- sqrt(dx^2 + dy^2)
    if (!is.finite(len) || len < 1e-9) return(c(0, -1))
    c(dx / len, dy / len)
  }

  # Helper to shorten very long axis titles gracefully so they stay inside margins
  wrap_axis_label <- function(txt, width = 28) {
    paste(strwrap(txt, width = width), collapse = "\n")
  }

  nx <- nrow(z_t)
  ny <- ncol(z_t)
  base_center <- trans3d(mean(x_coords), mean(y_coords), z_min_val, p_mat)

  # Choose whichever X-edge (y = 1 vs y = ny) sits lower (front-facing) on screen
  x_edge_1 <- trans3d(mean(x_coords), 1, z_min_val, p_mat)
  x_edge_2 <- trans3d(mean(x_coords), ny, z_min_val, p_mat)
  y_for_x <- if (x_edge_1$y <= x_edge_2$y) 1 else ny
  x_mid <- if (y_for_x == 1) x_edge_1 else x_edge_2
  x_out <- unit_vec(x_mid$x - base_center$x, x_mid$y - base_center$y)

  # Choose whichever Y-edge (x = 1 vs x = nx) sits lower (front-facing) on screen
  y_edge_1 <- trans3d(1, mean(y_coords), z_min_val, p_mat)
  y_edge_2 <- trans3d(nx, mean(y_coords), z_min_val, p_mat)
  x_for_y <- if (y_edge_1$y <= y_edge_2$y) 1 else nx
  y_mid <- if (x_for_y == 1) y_edge_1 else y_edge_2
  y_out <- unit_vec(y_mid$x - base_center$x, y_mid$y - base_center$y)

  # Project and draw Drug A (X axis) concentrations along the front-facing X edge
  x_labels <- colnames(mat_flipped)
  x_step <- if (nx > 8) 2L else 1L
  x_adj_x <- if (x_out[1] > 0.25) 0 else if (x_out[1] < -0.25) 1 else 0.5
  x_adj_y <- if (x_out[2] < -0.2) 1 else if (x_out[2] > 0.2) 0 else 0.5
  for (i in seq(1L, nx, by = x_step)) {
    pt <- trans3d(i, y_for_x, z_min_val, p_mat)
    tick_x <- pt$x + x_out[1] * 0.030 * span
    tick_y <- pt$y + x_out[2] * 0.030 * span
    segments(pt$x, pt$y, pt$x + x_out[1] * 0.012 * span, pt$y + x_out[2] * 0.012 * span,
             col = "#475569", lwd = 0.8, xpd = TRUE)
    text(tick_x, tick_y, labels = x_labels[i], cex = 0.64, adj = c(x_adj_x, x_adj_y), col = "#1e293b", xpd = TRUE)
  }
  x_title_offset <- if (abs(x_out[1]) > 0.45) 0.24 else 0.19
  text(x_mid$x + x_out[1] * x_title_offset * span, x_mid$y + x_out[2] * x_title_offset * span,
       labels = wrap_axis_label(xlab_text, 24), cex = 0.80, font = 2,
       adj = c(x_adj_x, x_adj_y), col = "#0f172a", xpd = TRUE)

  # Project and draw Drug B (Y axis) concentrations along the front-facing Y edge
  y_labels <- rownames(mat_flipped)
  y_step <- if (ny > 8) 2L else 1L
  y_adj_x <- if (y_out[1] > 0.25) 0 else if (y_out[1] < -0.25) 1 else 0.5
  y_adj_y <- if (y_out[2] < -0.2) 1 else if (y_out[2] > 0.2) 0 else 0.5
  for (j in seq(1L, ny, by = y_step)) {
    pt <- trans3d(x_for_y, j, z_min_val, p_mat)
    tick_x <- pt$x + y_out[1] * 0.030 * span
    tick_y <- pt$y + y_out[2] * 0.030 * span
    segments(pt$x, pt$y, pt$x + y_out[1] * 0.012 * span, pt$y + y_out[2] * 0.012 * span,
             col = "#475569", lwd = 0.8, xpd = TRUE)
    text(tick_x, tick_y, labels = y_labels[j], cex = 0.64, adj = c(y_adj_x, y_adj_y), col = "#1e293b", xpd = TRUE)
  }
  y_title_offset <- if (abs(y_out[1]) > 0.45) 0.24 else 0.19
  text(y_mid$x + y_out[1] * y_title_offset * span, y_mid$y + y_out[2] * y_title_offset * span,
       labels = wrap_axis_label(ylab_text, 24), cex = 0.80, font = 2,
       adj = c(y_adj_x, y_adj_y), col = "#0f172a", xpd = TRUE)

  # Place Z-axis ticks and label on the leftmost vertical box corner so they never cross the surface
  corners <- list(c(1, 1), c(nx, 1), c(1, ny), c(nx, ny))
  corner_x <- vapply(corners, function(cc) trans3d(cc[1], cc[2], z_min_val, p_mat)$x, numeric(1))
  z_corner <- corners[[which.min(corner_x)]]

  z_ticks <- pretty(c(z_min_val, z_max_val), n = 5)
  z_ticks <- z_ticks[z_ticks >= z_min_val & z_ticks <= z_max_val]
  for (zt in z_ticks) {
    pt <- trans3d(z_corner[1], z_corner[2], zt, p_mat)
    segments(pt$x, pt$y, pt$x - 0.014 * span, pt$y, col = "#475569", lwd = 0.8, xpd = TRUE)
    lbl <- if (flip_z) abs(zt) else zt
    text(pt$x - 0.022 * span, pt$y, labels = formatC(lbl, digits = 3, format = "fg"),
         cex = 0.68, adj = c(1, 0.5), col = "#1e293b", xpd = TRUE)
  }
  pt_zlab <- trans3d(z_corner[1], z_corner[2], mean(c(z_min_val, z_max_val)), p_mat)
  text(pt_zlab$x - 0.115 * span, pt_zlab$y, labels = zlab_text,
       cex = 0.82, font = 2, srt = 90, adj = c(0.5, 0.5), col = "#0f172a", xpd = TRUE)
}
