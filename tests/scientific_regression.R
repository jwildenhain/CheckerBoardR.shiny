source("SynergyCalculations.R")

# Two identical agents acting as dilutions of one another are Loewe additive.
dose <- c(0, .25, .5, 1, 2, 4)
additive <- outer(dose, dose, function(a, b) (a + b) / (1 + a + b))
dimnames(additive) <- list(as.character(dose), as.character(dose))
fit <- calculate_synergy(additive, data_type = "inhibition", use_fit = TRUE)
stopifnot(!is.null(fit$single_fit_A), !is.null(fit$single_fit_B),
          max(abs(fit$Loewe$scores)) < 0.001,
          abs(fit$Loewe$expected[4,4] - 2/3) < 0.001)
p <- c(0, 1, 1, 1)
stopifnot(all(inverse_4pl(c(-.2, 0, .5, 1, 1.1), p) == c(0, 0, 1, Inf, Inf)))
linear <- calculate_synergy(additive, data_type = "inhibition", use_fit = FALSE)
stopifnot(abs(linear$Loewe$expected[4,4] - 2/3) < 1e-7,
          abs(linear$Loewe$expected[6,6] - .8) < 1e-7,
          linear$Loewe$limited[6,6], !linear$Loewe$limited[4,4])
cat("PASS: analytic Loewe additivity, inverse domain and interpolated limits\n")

suppressPackageStartupMessages(srv <- source("server.R")$value)

# Perturb only one well of a rectangular grid, off the diagonal.
x <- read.csv("antagonism.csv", row.names = 1, check.names = FALSE)[1:4,1:5]
y <- x
y[2,3] <- y[2,3] - .2
r <- calculate_replicate_synergy(list(x, y), iterations = 40, use_fit = FALSE)
stopifnot(abs(r$replicate_statistics$Bliss$scores$sem[2,3] - .1) < 1e-8)
for (fx in c(FALSE, TRUE)) for (fy in c(FALSE, TRUE)) for (fz in c(FALSE, TRUE)) {
  for (metric in c("sem","ci")) {
    plot <- ggplot_synergy_heatmap(r, flip_x = fx, flip_y = fy, flip_z = fz, uncertainty_display = metric)
    data <- plot$data
    coord <- cbind(as.character(data$DrugB), as.character(data$DrugA))
    expected <- r$Bliss$scores[coord]
    stats <- r$replicate_statistics$Bliss$scores
    suffix <- if (metric == "sem") sprintf("±%.3f", stats$sem[coord]) else
      sprintf("[%.3f, %.3f]", stats$ci_lower[coord], stats$ci_upper[coord])
    stopifnot(all(data$Score == expected), all(endsWith(data$Label, suffix)),
              all(startsWith(data$Label, ifelse(abs(expected)<.1, sprintf("%.3f",expected),sprintf("%.2f",expected)))))
    legend <- plot$scales$get_scales("fill")
    stopifnot(legend$map(-.1, limits=c(-.1,.1)) != legend$map(.1, limits=c(-.1,.1)))
  }
}
surface <- plotly_build(plotly_synergy_surface(r, flip_z = TRUE))$x
stopifnot(identical(surface$layout$scene$zaxis$autorange, "reversed"),
          all(surface$data[[1]]$z == r$Bliss$scores),
          grepl("-0.04",surface$data[[1]]$text[2,2],fixed=TRUE))
cat("PASS: rectangular SEM and CI labels, signed heatmaps and Plotly inversion\n")

example <- read.csv("www/catalogue/matrices/oneil-mk-1775-niraparib-ocubm-block-1.csv", row.names=1, check.names=FALSE)
iso <- ggplot_isobologram(calculate_synergy(example, data_type="inhibition_percent"))
has_layer <- function(plot, geom) any(vapply(plot$layers, function(layer) inherits(layer$geom, geom), logical(1)))
stopifnot(!has_layer(iso, "GeomSegment"), !has_layer(iso, "GeomPolygon"),
          grepl("unavailable", iso$labels$caption), !grepl("EC50",iso$labels$subtitle))
iso50 <- ggplot_isobologram(calculate_synergy(additive, data_type="inhibition", fici_endpoint=.5))
stopifnot(has_layer(iso50,"GeomSegment"), has_layer(iso50,"GeomPolygon"),
          !grepl("Dotted", iso50$labels$caption))
cat("PASS: endpoint-specific isobologram reference and caption\n")

stopifnot(all(extract_concentration(c("1e-05uM","5E-05µg/mL","1e3nM","X.25uM","control")) ==
              c(1e-5,5e-5,1000,.25,0)))
tiny <- additive
colnames(tiny) <- paste0(dose * 1e-10, "uM")
stopifnot(all(calculate_synergy(tiny,"inhibition",use_fit=FALSE)$conc_A == dose * 1e-10))
grid <- parse_pasted_grid(paste(readLines("antagonism.csv"),collapse="\n"), ",")
stopifnot(identical(grid,read.csv("antagonism.csv",row.names=1,check.names=FALSE)))
for (sep in c(",", "\t", ";")) {
  csv <- gsub(",",sep,",0,1,2\n0,1,.8,.7\n2,.6,.4,.3",fixed=TRUE)
  g <- parse_pasted_grid(csv, sep)
  stopifnot(identical(dim(g), c(2L,3L)), identical(rownames(g),c("0","2")),g[2,3] == .3)
}
plain <- parse_pasted_grid("0,1,2\n1,.8,.7\n.6,.4,.3",",")
stopifnot(identical(dim(plain), c(2L,3L)))
cat("PASS: scientific notation, tiny nonzero doses and delimited import\n")

shiny::testServer(srv, {
  session$setInputs(dataInput="3", clearText_button=0, fileSepP="1",
    myData=paste(readLines("antagonism.csv"),collapse="\n"), dataType="viability",
    ctrlRow=1, ctrlCol=1, ficiEndpoint=90, bootstrapIterations=20,
    useFit=FALSE, baselineMethod="none", synergyModel="Bliss", plotValue="score")
  stopifnot(identical(dim(dataM()),c(8L,8L)))
  for (view in c("score","reference","observed","fitted","original")) {
    model <- switch(view, fitted="ZIP",original="Data","Bliss")
    session$setInputs(synergyModel=model, plotValue=view)
    selected <- select_analysis_matrix(synergyResults(), model, view)
    stopifnot(grepl(selected$title,output$methodsSnippet,fixed=TRUE),
              grepl(sprintf("mean %.3f",mean(selected$matrix)),output$methodsSnippet,fixed=TRUE))
  }
})
cat("PASS: Shiny paste and methods text across all matrix types\n")
