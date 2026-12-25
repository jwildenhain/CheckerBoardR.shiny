#
# server.R
# Premium server logic for CheckerBoardR.shiny.
# Connects the new calculation engine and visualizers with dynamic reactivity.
#

library(shiny)
library(plotly)
source("SynergyCalculations.R")
source("Make3DPlotFunctions.R")
source("Comparison.R")
source("AnalysisReport.R")
source("PublishedExamples.R", local = TRUE)

# Sanitize errors shown in the browser and bound upload/resource limits server-side.
# Full un-sanitized traces are still written to /var/log/shiny-server/.
options(shiny.sanitize.errors = TRUE, shiny.maxRequestSize = 5 * 1024^2)

MAX_MATRIX_DIM <- 50L
MAX_REPLICATE_FILES <- 25L
MAX_PASTE_BYTES <- 512 * 1024L

clamp_num <- function(value, lo, hi, default) {
  v <- suppressWarnings(as.numeric(value))
  if (length(v) != 1 || !is.finite(v)) return(default)
  min(max(v, lo), hi)
}

safe_read_xml_text <- function(raw_text) {
  if (grepl("<!\\s*(DOCTYPE|ENTITY)", raw_text, ignore.case = TRUE, perl = TRUE)) {
    stop("XML DTD and entity declarations are not permitted.")
  }
  xml2::read_xml(raw_text, options = c("NOBLANKS", "NONET"))
}

SAMPLE_FILES <- c(
  "1" = "testData3.tab",
  "2" = "anticancer_synergy.tab",
  "3" = "antagonism.csv",
  "4" = "paclitaxel_carboplatin.json",
  "5" = "fluconazole_voriconazole.xml",
  "6" = "testData.xlsx"
)

sample_content_type <- function(path) {
  switch(tolower(tools::file_ext(path)),
         csv = "text/csv", tab = "text/tab-separated-values",
         tsv = "text/tab-separated-values", json = "application/json",
         xml = "application/xml",
         xlsx = "application/vnd.openxmlformats-officedocument.spreadsheetml.sheet",
         "application/octet-stream")
}

read_excel_condition_labels <- function(path) {
  tryCatch({
    sheets <- readxl::excel_sheets(path)
    sheet_name <- if ("Conditions" %in% sheets) "Conditions" else if (length(sheets) >= 2) sheets[[2]] else NULL
    if (is.null(sheet_name)) return(NULL)
    metadata <- as.data.frame(readxl::read_excel(path, sheet = sheet_name), stringsAsFactors = FALSE)
    if (!all(c("Field", "Value") %in% colnames(metadata))) return(NULL)
    values <- setNames(trimws(as.character(metadata$Value)), trimws(as.character(metadata$Field)))
    if (!all(c("Condition A", "Condition B") %in% names(values))) return(NULL)
    if (!nzchar(values[["Condition A"]]) || !nzchar(values[["Condition B"]])) return(NULL)
    list(a = values[["Condition A"]], b = values[["Condition B"]], derived = TRUE)
  }, error = function(e) NULL)
}

standardize_checkerboard_labels <- function(data) {
  data <- as.data.frame(data, check.names = FALSE)
  if (is.null(colnames(data)) || all(colnames(data) == paste0("V", seq_len(ncol(data))))) {
    colnames(data) <- paste0(seq(0, length.out = ncol(data)), "uM")
  }
  if (is.null(rownames(data)) || all(rownames(data) == as.character(seq_len(nrow(data))))) {
    rownames(data) <- paste0(seq(0, length.out = nrow(data)), "uM")
  }
  colnames(data) <- format_concentration_labels(colnames(data))
  rownames(data) <- format_concentration_labels(rownames(data))
  data
}

# Labelled grids start with an empty corner or a row heading (e.g. "conc").
# A header consisting only of doses has no row-label column.
parse_pasted_grid <- function(text, sep) {
  raw <- read.table(text = text, sep = sep, header = FALSE, colClasses = "character",
                    quote = '"', comment.char = "", strip.white = TRUE, na.strings = NULL,
                    check.names = FALSE, row.names = NULL, fill = FALSE)
  if (nrow(raw) < 3 || ncol(raw) < 2) stop("Paste a concentration header and at least two rows.")
  header <- unlist(raw[1, ], use.names = FALSE)
  labelled <- !grepl("^(X?[+.0-9]|control$|ctrl$|untreated$|vehicle$)", header[1], ignore.case = TRUE)
  values <- raw[-1, , drop = FALSE]
  if (labelled) {
    rownames(values) <- values[[1]]
    values <- values[-1]
    header <- header[-1]
  } else {
    rownames(values) <- NULL
  }
  names(values) <- header
  values[] <- lapply(values, as.numeric)
  values
}

shinyServer(function(input, output, session) {
  published <- published_example(input, output, session)

  for (sample_index in seq_along(SAMPLE_FILES)) {
    local({
      index <- sample_index
      source_path <- unname(SAMPLE_FILES[[index]])
      output[[paste0("downloadSample", index)]] <- downloadHandler(
        filename = function() basename(source_path),
        content = function(file) {
          if (!file.copy(source_path, file, overwrite = TRUE)) stop("Unable to prepare sample download.")
        },
        contentType = sample_content_type(source_path)
      )
    })
  }
  
  # Quick-start button on About/News/FAQ sidebar switches directly to live visualization
  observeEvent(input$launchVisualization, {
    updateTabsetPanel(session, "tabs1", selected = "Data visualization")
  })

  # Reactive handler to clear text input field
  observe({
    if (input$clearText_button == 0) return()
    isolate({ updateTextInput(session, "myData", label = "", value = "") })
  })

  uploadedMatrices <- reactive({
    in_files <- input$upload
    if (is.null(in_files) || nrow(in_files) == 0) return(NULL)
    shiny::validate(shiny::need(
      nrow(in_files) <= MAX_REPLICATE_FILES,
      sprintf("At most %d replicate files may be uploaded at once.", MAX_REPLICATE_FILES)
    ))
    separator <- switch(input$fileSepDF, '1' = ",", '2' = "\t", '3' = ";")
    matrices <- lapply(in_files$datapath, function(path) {
      parsed <- if (isTRUE(input$fileHeader)) {
        read.table(path, sep = separator, header = TRUE, row.names = 1,
                   fill = TRUE, check.names = FALSE)
      } else {
        read.table(path, sep = separator, header = FALSE, fill = TRUE,
                   check.names = FALSE)
      }
      standardize_checkerboard_labels(parsed)
    })
    reference_dim <- dim(matrices[[1]])
    reference_names <- dimnames(matrices[[1]])
    shiny::validate(shiny::need(
      all(vapply(matrices, function(x) identical(dim(x), reference_dim), logical(1))),
      "Replicate matrices must have identical dimensions."
    ))
    shiny::validate(shiny::need(
      all(vapply(matrices, function(x) identical(dimnames(x), reference_names), logical(1))),
      "Replicate matrices must have identical row and column concentration labels."
    ))
    matrices
  })
  
  # *** Read raw data matrix from different sources ***
  dataM <- reactive({
    if (identical(input$dataInput, "4")) return(published$current())
    if (input$dataInput == 1) {
      # Sample Data
      if (input$sampleData == 1) {
        data <- read.table("testData3.tab", sep = "\t", header = FALSE)			
      } else if (input$sampleData == 2) {
        data <- read.table("anticancer_synergy.tab", sep = "\t", header = TRUE, row.names = 1, check.names = FALSE)
      } else if (input$sampleData == 3) {
        data <- read.table("antagonism.csv", sep = ",", header = TRUE, row.names = 1, check.names = FALSE)
      } else if (input$sampleData == 4) {
        # Load JSON and update Shiny GUI input controls reactively!
        library(jsonlite)
        payload <- fromJSON("paclitaxel_carboplatin.json")
        conc_a <- as.numeric(payload$concentrations_a)
        conc_b <- as.numeric(payload$concentrations_b)
        mat <- as.matrix(payload$matrix)
        colnames(mat) <- paste0(conc_a, "uM")
        rownames(mat) <- paste0(conc_b, "uM")
        if (!is.null(payload$settings)) {
          if (!is.null(payload$settings$synergy_model)) updateSelectInput(session, "synergyModel", selected = payload$settings$synergy_model)
          if (!is.null(payload$settings$theme_preset)) updateSelectInput(session, "themePreset", selected = payload$settings$theme_preset)
          if (!is.null(payload$settings$plot_engine)) updateSelectInput(session, "plotEngine", selected = payload$settings$plot_engine)
          if (!is.null(payload$settings$orientation)) updateRadioButtons(session, "myOrientation", selected = payload$settings$orientation)
          if (!is.null(payload$data_type)) updateRadioButtons(session, "dataType", selected = payload$data_type)
        }
        data <- as.data.frame(mat)
      } else if (input$sampleData == 5) {
        # Load XML and update Shiny GUI input controls reactively!
        library(xml2)
        xml_doc <- read_xml("fluconazole_voriconazole.xml")
        drug_a_node <- xml_find_first(xml_doc, "//drug_a")
        conc_a <- as.numeric(strsplit(xml_text(xml_find_first(drug_a_node, "./concentrations")), ",")[[1]])
        drug_b_node <- xml_find_first(xml_doc, "//drug_b")
        conc_b <- as.numeric(strsplit(xml_text(xml_find_first(drug_b_node, "./concentrations")), ",")[[1]])
        data_type <- xml_text(xml_find_first(xml_doc, "//data_representation"))
        row_nodes <- xml_find_all(xml_doc, "//matrix/row")
        mat <- matrix(0, nrow = length(row_nodes), ncol = length(conc_a))
        for (idx in seq_along(row_nodes)) {
          mat[idx, ] <- as.numeric(strsplit(xml_text(row_nodes[idx]), ",")[[1]])
        }
        colnames(mat) <- paste0(conc_a, "uM")
        rownames(mat) <- paste0(conc_b, "uM")
        settings_node <- xml_find_first(xml_doc, "//settings")
        if (!is.na(settings_node)) {
          syn_model <- xml_text(xml_find_first(settings_node, "./synergy_model"))
          plot_eng <- xml_text(xml_find_first(settings_node, "./plot_engine"))
          theme_pre <- xml_text(xml_find_first(settings_node, "./theme_preset"))
          orient <- xml_text(xml_find_first(settings_node, "./orientation"))
          if (!is.na(syn_model)) updateSelectInput(session, "synergyModel", selected = syn_model)
          if (!is.na(theme_pre)) updateSelectInput(session, "themePreset", selected = theme_pre)
          if (!is.na(plot_eng)) updateSelectInput(session, "plotEngine", selected = plot_eng)
          if (!is.na(orient)) updateRadioButtons(session, "myOrientation", selected = orient)
          if (!is.na(data_type)) updateRadioButtons(session, "dataType", selected = data_type)
        }
        data <- as.data.frame(mat)
      } else {
        # Load Excel Spreadsheet (.xlsx)
        library(readxl)
        excel_data <- read_excel("testData.xlsx", sheet = 1, .name_repair = "minimal")
        # Convert first column to row names
        df <- as.data.frame(excel_data, check.names = FALSE)
        rownames(df) <- df[, 1]
        df <- df[, -1]
        data <- df
      }
    } else if (input$dataInput == 2) {
      matrices <- uploadedMatrices()
      if (is.null(matrices)) return(NULL)
      data <- as.data.frame(Reduce(`+`, lapply(matrices, as.matrix)) / length(matrices), check.names = FALSE)
    } else {
      # Pasted Text Data
      if (is.null(input$myData) || input$myData == "") return(NULL)
      shiny::validate(shiny::need(
        nchar(input$myData, type = "bytes") <= MAX_PASTE_BYTES,
        "Pasted payload exceeds the 512 KB safety limit."
      ))
      
      raw_txt <- trimws(input$myData)
      
      if (startsWith(raw_txt, "{") || startsWith(raw_txt, "[")) {
        # 1. JSON Payload parsing
        library(jsonlite)
        payload <- fromJSON(raw_txt)
        conc_a <- as.numeric(payload$concentrations_a)
        conc_b <- as.numeric(payload$concentrations_b)
        mat <- as.matrix(payload$matrix)
        
        colnames(mat) <- paste0(conc_a, "uM")
        rownames(mat) <- paste0(conc_b, "uM")
        
        # Update inputs reactively if settings exist
        if (!is.null(payload$settings)) {
          if (!is.null(payload$settings$synergy_model)) updateSelectInput(session, "synergyModel", selected = payload$settings$synergy_model)
          if (!is.null(payload$settings$theme_preset)) updateSelectInput(session, "themePreset", selected = payload$settings$theme_preset)
          if (!is.null(payload$settings$plot_engine)) updateSelectInput(session, "plotEngine", selected = payload$settings$plot_engine)
          if (!is.null(payload$settings$orientation)) updateRadioButtons(session, "myOrientation", selected = payload$settings$orientation)
          if (!is.null(payload$data_type)) updateRadioButtons(session, "dataType", selected = payload$data_type)
        }
        
        data <- as.data.frame(mat)
      } else if (startsWith(raw_txt, "<")) {
        # 2. XML Payload parsing
        library(xml2)
        xml_doc <- safe_read_xml_text(raw_txt)
        
        # Drug A
        drug_a_node <- xml_find_first(xml_doc, "//drug_a")
        conc_a_txt <- xml_text(xml_find_first(drug_a_node, "./concentrations"))
        conc_a <- as.numeric(strsplit(conc_a_txt, ",")[[1]])
        
        # Drug B
        drug_b_node <- xml_find_first(xml_doc, "//drug_b")
        conc_b_txt <- xml_text(xml_find_first(drug_b_node, "./concentrations"))
        conc_b <- as.numeric(strsplit(conc_b_txt, ",")[[1]])
        
        # Data type
        data_rep_node <- xml_find_first(xml_doc, "//data_representation")
        data_type <- xml_text(data_rep_node)
        
        # Matrix
        row_nodes <- xml_find_all(xml_doc, "//matrix/row")
        mat <- matrix(0, nrow = length(row_nodes), ncol = length(conc_a))
        for (idx in seq_along(row_nodes)) {
          row_vals <- as.numeric(strsplit(xml_text(row_nodes[idx]), ",")[[1]])
          mat[idx, ] <- row_vals
        }
        
        colnames(mat) <- paste0(conc_a, "uM")
        rownames(mat) <- paste0(conc_b, "uM")
        
        # Settings
        settings_node <- xml_find_first(xml_doc, "//settings")
        if (!is.na(settings_node)) {
          syn_model <- xml_text(xml_find_first(settings_node, "./synergy_model"))
          plot_eng <- xml_text(xml_find_first(settings_node, "./plot_engine"))
          theme_pre <- xml_text(xml_find_first(settings_node, "./theme_preset"))
          orient <- xml_text(xml_find_first(settings_node, "./orientation"))
          
          if (!is.na(syn_model)) updateSelectInput(session, "synergyModel", selected = syn_model)
          if (!is.na(theme_pre)) updateSelectInput(session, "themePreset", selected = theme_pre)
          if (!is.na(plot_eng)) updateSelectInput(session, "plotEngine", selected = plot_eng)
          if (!is.na(orient)) updateRadioButtons(session, "myOrientation", selected = orient)
          if (!is.na(data_type)) updateRadioButtons(session, "dataType", selected = data_type)
        }
        
        data <- as.data.frame(mat)
      } else {
        mySep <- switch(input$fileSepP, '1' = ",", '2' = "\t", '3' = ";")
        # trimws() would remove the empty corner from tab-separated grids.
        data <- parse_pasted_grid(input$myData, mySep)
      }
    }
    
    standardize_checkerboard_labels(data)
  })

  analysisMatrices <- reactive({
    if (input$dataInput == 2) {
      matrices <- uploadedMatrices()
      if (is.null(matrices)) return(NULL)
      return(matrices)
    }
    current <- dataM()
    if (is.null(current)) return(NULL)
    list(current)
  })

  derivedConditionLabels <- reactive({
    labels <- list(a = "Drug A", b = "Drug B", derived = FALSE)
    if (input$dataInput == 1) {
      source_name <- unname(SAMPLE_FILES[[as.character(input$sampleData)]])
      labels <- condition_names_from_filename(source_name)
      if (!isTRUE(labels$derived) && identical(as.character(input$sampleData), "6")) {
        excel_labels <- read_excel_condition_labels(source_name)
        if (!is.null(excel_labels)) labels <- excel_labels
      }
    } else if (input$dataInput == 2 && !is.null(input$upload) && nrow(input$upload) > 0) {
      labels <- condition_names_from_filename(input$upload$name[[1]])
    } else if (input$dataInput == 3 && !is.null(input$myData) && nzchar(trimws(input$myData))) {
      raw_text <- trimws(input$myData)
      if (startsWith(raw_text, "{") || startsWith(raw_text, "[")) {
        payload <- tryCatch(jsonlite::fromJSON(raw_text), error = function(e) NULL)
        if (!is.null(payload) && length(payload$drug_a) == 1 && length(payload$drug_b) == 1) {
          labels <- list(a = as.character(payload$drug_a), b = as.character(payload$drug_b), derived = TRUE)
        }
      } else if (startsWith(raw_text, "<")) {
        xml_labels <- tryCatch({
          document <- safe_read_xml_text(raw_text)
          list(a = xml2::xml_attr(xml2::xml_find_first(document, "//drug_a"), "name"),
               b = xml2::xml_attr(xml2::xml_find_first(document, "//drug_b"), "name"),
               derived = TRUE)
        }, error = function(e) NULL)
        if (!is.null(xml_labels) && nzchar(xml_labels$a) && nzchar(xml_labels$b)) labels <- xml_labels
      }
    }
    if (identical(input$dataInput, "4")) {
      entry <- req(published$record())
      return(list(a = entry$a, b = entry$b, derived = TRUE,
        axis_a = paste0(entry$a, " (", entry$unit, ")"), axis_b = paste0(entry$b, " (", entry$unit, ")")))
    }
    labels$axis_a <- paste(labels$a, "Concentration")
    labels$axis_b <- paste(labels$b, "Concentration")
    labels
  })

  activeConditionLabels <- reactive({
    labels <- derivedConditionLabels()
    if (isTRUE(input$labelsTitle)) {
      if (!is.null(input$myXlab) && nzchar(trimws(input$myXlab))) labels$axis_a <- trimws(input$myXlab)
      if (!is.null(input$myYlab) && nzchar(trimws(input$myYlab))) labels$axis_b <- trimws(input$myYlab)
    }
    labels
  })

  observeEvent(derivedConditionLabels(), {
    labels <- derivedConditionLabels()
    if (!isTRUE(input$labelsTitle)) {
      updateTextInput(session, "myXlab", value = labels$axis_a)
      updateTextInput(session, "myYlab", value = labels$axis_b)
    }
    updateCheckboxInput(session, "flipDataX", label = paste0("Flip data by X-axis (", labels$a, ")"))
    updateCheckboxInput(session, "flipDataY", label = paste0("Flip data by Y-axis (", labels$b, ")"))
  }, ignoreInit = FALSE)

  effectiveDataType <- reactive({
    if (identical(input$dataInput, "4")) {
      return(if (req(published$record())$kind == "viability") "viability" else "inhibition_percent")
    }
    declared <- NULL
    if (input$dataInput == 3 && !is.null(input$myData) && nzchar(trimws(input$myData))) {
      raw_text <- trimws(input$myData)
      if (startsWith(raw_text, "{") || startsWith(raw_text, "[")) {
        declared <- tryCatch(jsonlite::fromJSON(raw_text)$data_type, error = function(e) NULL)
      } else if (startsWith(raw_text, "<")) {
        declared <- tryCatch(xml2::xml_text(xml2::xml_find_first(safe_read_xml_text(raw_text), "//data_representation")),
                             error = function(e) NULL)
      }
    } else if (input$dataInput == 1 && input$sampleData == 4) {
      declared <- tryCatch(jsonlite::fromJSON("paclitaxel_carboplatin.json")$data_type, error = function(e) NULL)
    } else if (input$dataInput == 1 && input$sampleData == 5) {
      declared <- tryCatch(xml2::xml_text(xml2::xml_find_first(xml2::read_xml("fluconazole_voriconazole.xml"), "//data_representation")),
                           error = function(e) NULL)
    }
    if (length(declared) == 1 && declared %in% c("viability", "inhibition")) declared else input$dataType
  })
  
  # *** Perform robust synergy calculations reactive pipeline ***
  synergyResults <- reactive({
    # Archive coordinates must never enter the dose-dependent model pipeline.
    req(!published$growth_only())
    matrices <- analysisMatrices()
    if (is.null(matrices)) return(NULL)
    df <- matrices[[1]]
    
    shiny::validate(
      shiny::need(nrow(df) >= 2 && ncol(df) >= 2, "A checkerboard requires at least two rows and columns."),
      shiny::need(nrow(df) <= MAX_MATRIX_DIM && ncol(df) <= MAX_MATRIX_DIM,
                  sprintf("Matrix dimensions exceed the %dx%d safety limit.", MAX_MATRIX_DIM, MAX_MATRIX_DIM)),
      shiny::need(identical(input$dataInput, "4") || (input$ctrlRow >= 1 && input$ctrlCol >= 1 && input$ctrlRow <= nrow(df) && input$ctrlCol <= ncol(df)), "Control coordinates are outside the matrix.")
    )
    withProgress(message = "Evaluating synergy models...", value = 0.3, {
      setProgress(message = "Executing calculations...", value = 0.6)
      safe_fici_pct <- clamp_num(input$ficiEndpoint, 1, 100, 90)
      safe_boot_iters <- as.integer(round(clamp_num(input$bootstrapIterations, 20, 5000, 200)))
      common_args <- list(
        data_type = effectiveDataType(),
        use_fit = isTRUE(input$useFit),
        control_row = if (!identical(input$dataInput, "4") && effectiveDataType() == "viability") as.integer(input$ctrlRow) else 1L,
        control_col = if (!identical(input$dataInput, "4") && effectiveDataType() == "viability") as.integer(input$ctrlCol) else 1L,
        baseline_method = if (is.null(input$baselineMethod) || !(input$baselineMethod %in% c("none", "negative", "all"))) "none" else input$baselineMethod,
        fici_endpoint = safe_fici_pct / 100
      )
      res <- if (length(matrices) > 1) {
        do.call(calculate_replicate_synergy, c(list(
          matrices = matrices,
          iterations = safe_boot_iters
        ), common_args))
      } else {
        do.call(calculate_synergy, c(list(xx = df), common_args))
      }
      res$settings <- common_args
      if (length(matrices) > 1) {
        res$settings$iterations <- safe_boot_iters
        res$settings$seed <- 123L
      }
      condition_labels <- activeConditionLabels()
      res$condition_A <- condition_labels$a
      res$condition_B <- condition_labels$b
      res$axis_label_A <- condition_labels$axis_a
      res$axis_label_B <- condition_labels$axis_b
      setProgress(message = "Finalizing visualization grids...", value = 0.9)
      res
    })
  })

  observeEvent(input$synergyModel, {
    model <- if (is.null(input$synergyModel)) "Bliss" else input$synergyModel
    choices <- if (model == "Data") {
      c("Observed inhibition" = "observed", "Original inhibition" = "original")
    } else if (model == "ZIP") {
      c("Synergy score" = "score", "Reference effect" = "reference",
        "Fitted response" = "fitted", "Observed inhibition" = "observed")
    } else {
      c("Synergy score" = "score", "Reference effect" = "reference",
        "Observed inhibition" = "observed")
    }
    # A model change starts from its primary analytical view: score for a
    # reference model and observed inhibition for raw Data. Users can then
    # deliberately switch to reference, fitted, or observed matrices.
    updateSelectInput(session, "plotValue", choices = choices, selected = unname(choices)[1])
  }, ignoreInit = FALSE)

  observeEvent(synergyResults(), {
    res <- synergyResults()
    req(res)
    a_choices <- setNames(seq_along(colnames(res$adjusted_inhibition)), colnames(res$adjusted_inhibition))
    b_choices <- setNames(seq_along(rownames(res$adjusted_inhibition)), rownames(res$adjusted_inhibition))
    updateSelectInput(session, "barometerA", choices = a_choices,
                      selected = if (length(a_choices) > 1) 2 else 1,
                      label = paste(activeConditionLabels()$a, "concentration:"))
    updateSelectInput(session, "barometerB", choices = b_choices,
                      selected = if (length(b_choices) > 1) 2 else 1,
                      label = paste(activeConditionLabels()$b, "concentration:"))
  }, ignoreInit = FALSE)
  
  # *** Render matrix data preview table ***
  output$filetable <- renderTable({
    df <- dataM()
    if (is.null(df)) return(NULL)
    
    # Return limited preview for neat visualization
    if (nrow(df) > 100) {
      df[1:100, 1:min(ncol(df), 20)]
    } else {
      df[, 1:min(ncol(df), 20)]
    }
  }, rownames = TRUE)
  
  # *** Render interactive 3D Plotly Surface ***
  output$plotlyPlot <- renderPlotly({
    # A NULL plot can still yield an empty widget and a spurious view event.
    res <- req(synergyResults())
    
    plotly_synergy_surface(
      res, 
      input$synergyModel, 
      input$themePreset,
      # Camera-only changes use relayout below, avoiding a rebuilt WebGL surface.
      camera_theta = isolate(input$plotlyTheta),
      camera_phi = isolate(input$plotlyPhi),
      camera_zoom = isolate(input$plotlyZoom),
      flip_x = isTRUE(input$flipDataX),
      flip_y = isTRUE(input$flipDataY),
      flip_z = isTRUE(input$flipDataZ),
      value_type = input$plotValue
    ) |> htmlwidgets::onRender("function(el) {
      var ready = function() {
        if (window.checkerboardPlotReady) window.checkerboardPlotReady();
      };
      el.on('plotly_afterplot', ready);
      Promise.all(el._promises || []).then(function() {
        requestAnimationFrame(function() { requestAnimationFrame(ready); });
      });
    }")
  })

  observeEvent(list(input$plotlyTheta, input$plotlyPhi, input$plotlyZoom), {
    req(input$plotEngine == "3d_plotly")
    theta <- input$plotlyTheta * pi / 180
    phi <- input$plotlyPhi * pi / 180
    plotlyProxy("plotlyPlot", session) |>
      plotlyProxyInvoke("relayout", list("scene.camera.eye" = list(
        x = input$plotlyZoom * cos(phi) * sin(theta),
        y = input$plotlyZoom * cos(phi) * cos(theta),
        z = input$plotlyZoom * sin(phi)
      )))
  }, ignoreInit = TRUE)
  
  # *** Render modern 2D and 1D ggplot plots ***
  output$ggplotPlot <- renderPlot({
    req(!published$growth_only())
    tryCatch({
      res <- synergyResults()
      if (is.null(res)) return(NULL)
      
      # Robust safety guards for input parameters
      if (is.null(input$plotEngine) || length(input$plotEngine) == 0) return(NULL)
      if (is.null(input$synergyModel) || length(input$synergyModel) == 0) return(NULL)
      
      if (input$plotEngine == "2d_ggplot") {
        if (is.null(input$myOrientation) || length(input$myOrientation) == 0) return(NULL)
        p <- ggplot_synergy_heatmap(
          res, 
          input$synergyModel, 
          input$myOrientation, 
          input$themePreset, 
          input$myTitle,
          flip_x = isTRUE(input$flipDataX),
          flip_y = isTRUE(input$flipDataY),
          flip_z = isTRUE(input$flipDataZ),
          value_type = input$plotValue,
          uncertainty_display = input$uncertaintyDisplay
        )
        print(p)
      } else if (input$plotEngine == "1d_curves") {
        p <- ggplot_single_agent_fits(res, input$themePreset)
        print(p)
      } else if (input$plotEngine == "2d_isobologram") {
        p <- ggplot_isobologram(res, input$themePreset, input$myTitle,
                                flip_x = isTRUE(input$flipDataX), flip_y = isTRUE(input$flipDataY))
        print(p)
      } else {
        # Fallback Base R 3D view
        raw_plot(
          res,
          input$synergyModel,
          theme_preset = input$themePreset,
          theta = input$plotlyTheta,
          phi = input$plotlyPhi,
          flip_x = isTRUE(input$flipDataX),
          flip_y = isTRUE(input$flipDataY),
          flip_z = isTRUE(input$flipDataZ),
          value_type = input$plotValue
        )
      }
    }, error = function(e) {
      cat("RENDERPLOT_ERROR:", e$message, "\n")
      # Print traceback trace to stderr
      sink(stderr())
      print(traceback())
      sink()
      stop(e)
    })
  }, height = 550, width = 750)
  
  # *** Generate scientific summary statistics table ***
  output$checkerboardStatsTable <- renderTable({
    res <- synergyResults()
    if (is.null(res)) return(NULL)
    
    selected <- select_analysis_matrix(res, input$synergyModel, input$plotValue)
    scores <- selected$matrix
    par_name <- selected$title
    
    max_score <- max(scores, na.rm = TRUE)
    min_score <- min(scores, na.rm = TRUE)
    mean_score <- mean(scores, na.rm = TRUE)
    
    max_idx <- which(scores == max_score, arr.ind = TRUE)[1, ]
    min_idx <- which(scores == min_score, arr.ind = TRUE)[1, ]
    
    par_A <- res$single_fit_A
    par_B <- res$single_fit_B
    condition_a <- if (!is.null(res$condition_A)) res$condition_A else "Drug A"
    condition_b <- if (!is.null(res$condition_B)) res$condition_B else "Drug B"
    
    data.frame(
      Scientific_Metric = c(
        "Minimum FICI (ΣFIC)",
        "FICI interpretation",
        "FICI inhibition endpoint",
        sprintf("%s MIC at endpoint", condition_a),
        sprintf("%s MIC at endpoint", condition_b),
        paste("Max Synergy /", par_name),
        sprintf("Max Synergy Position (%s, %s)", condition_a, condition_b),
        paste("Max Antagonism / Min", par_name),
        sprintf("Max Antagonism Position (%s, %s)", condition_a, condition_b),
        "Mean Score across Screening Grid",
        sprintf("%s IC50 (Fitted 4PL Hill)", condition_a),
        sprintf("%s Hill Slope (Fitted 4PL Hill)", condition_a),
        sprintf("%s IC50 (Fitted 4PL Hill)", condition_b),
        sprintf("%s Hill Slope (Fitted 4PL Hill)", condition_b),
        "Baseline correction method",
        "Estimated fitted baseline",
        "Baseline correction applied",
        "Independent replicate matrices",
        "Bootstrap iterations"
      ),
      Computed_Value = c(
        if (is.finite(res$FICI$minimum)) sprintf("%.4f", res$FICI$minimum) else "Not calculable",
        res$FICI$interpretation,
        sprintf("%.1f%%", 100 * res$FICI$endpoint),
        if (is.finite(res$FICI$mic_A)) sprintf("%.6g", res$FICI$mic_A) else "Not reached",
        if (is.finite(res$FICI$mic_B)) sprintf("%.6g", res$FICI$mic_B) else "Not reached",
        sprintf("%.4f", max_score),
        sprintf("%s, %s", colnames(scores)[max_idx[2]], rownames(scores)[max_idx[1]]),
        sprintf("%.4f", min_score),
        sprintf("%s, %s", colnames(scores)[min_idx[2]], rownames(scores)[min_idx[1]]),
        sprintf("%.4f", mean_score),
        if (!is.null(par_A)) sprintf("%.4f", par_A[3]) else "N/A (Linear Fallback)",
        if (!is.null(par_A)) sprintf("%.4f", par_A[4]) else "N/A (Linear Fallback)",
        if (!is.null(par_B)) sprintf("%.4f", par_B[3]) else "N/A (Linear Fallback)",
        if (!is.null(par_B)) sprintf("%.4f", par_B[4]) else "N/A (Linear Fallback)",
        res$baseline_method,
        sprintf("%.6f", res$baseline_value),
        if (isTRUE(res$baseline_applied)) "Yes" else "No",
        as.character(res$replicate_count),
        as.character(res$bootstrap_iterations)
      ),
      stringsAsFactors = FALSE
    )
  })

  output$barometerPlot <- renderPlot({
    res <- synergyResults()
    req(res, input$barometerA, input$barometerB)
    print(ggplot_synergy_barometer(res, input$barometerB, input$barometerA, input$themePreset))
  }, height = 330)

  output$barometerTable <- renderTable({
    res <- synergyResults()
    req(res, input$barometerA, input$barometerB)
    table <- synergy_barometer_data(res, input$barometerB, input$barometerA)
    table$Model <- as.character(table$Model)
    table$Reference <- sprintf("%.6f", table$Reference)
    table$Observed <- sprintf("%.6f", table$Observed)
    table$Delta <- sprintf("%.6f", table$Delta)
    table
  })

  output$methodsSnippet <- renderText({
    res <- synergyResults()
    req(res)
    selected <- select_analysis_matrix(res, input$synergyModel, input$plotValue)
    scores <- selected$matrix
    condition_a <- if (!is.null(res$condition_A)) res$condition_A else "Drug A"
    condition_b <- if (!is.null(res$condition_B)) res$condition_B else "Drug B"
    fici_clause <- if (is.finite(res$FICI$minimum)) {
      sprintf("Minimum FICI (Sigma-FIC) at the %.0f%% inhibition endpoint was %.3f (%s).",
              100 * res$FICI$endpoint, res$FICI$minimum, tolower(res$FICI$interpretation))
    } else if (is.finite(res$FICI$mic_A) && is.finite(res$FICI$mic_B)) {
      sprintf("No combination well reached the %.0f%% inhibition endpoint.", 100 * res$FICI$endpoint)
    } else {
      sprintf("Minimum FICI was not calculable at the %.0f%% inhibition endpoint because at least one single agent did not reach the threshold.",
              100 * res$FICI$endpoint)
    }
    fit_clause <- if (isTRUE(input$useFit)) {
      "Single-agent dose-response curves were fitted with a 4-parameter logistic (4PL) Hill model with monotonic linear interpolation fallback."
    } else {
      "Single-agent responses were evaluated directly using monotonic linear interpolation."
    }
    rep_clause <- if (isTRUE(res$replicate_count > 1)) {
      sprintf(" Across %d independent replicates, uncertainty was estimated via %d bootstrap resamples.",
              res$replicate_count, res$bootstrap_iterations)
    } else {
      ""
    }
    metric <- selected$title
    limit_clause <- if (grepl("^(Loewe|Consensus)", metric) && any(res$Loewe$limited)) {
      sprintf(" The Loewe estimate was limited by a response boundary in %d wells.", sum(res$Loewe$limited))
    } else ""
    sprintf(
      paste0(
        "Drug combination effects between %s and %s were analyzed using CheckerBoardR v2.2.0 ",
        "(https://checkerboardr.chemgrid.org/, https://github.com/jwildenhain/CheckerBoardR.shiny). ",
        "The associated ChemGRID resource is described by ",
        "Wildenhain et al. (2016, https://doi.org/10.1038/sdata.2016.95). ",
        "%s The %s matrix was summarized on a fractional scale ",
        "across the full grid (mean %.3f, maximum %.3f, minimum %.3f). Baseline correction was %s.%s %s%s"
      ),
      condition_a, condition_b, fit_clause, metric,
      mean(scores, na.rm = TRUE), max(scores, na.rm = TRUE), min(scores, na.rm = TRUE),
      res$baseline_method, limit_clause, fici_clause, rep_clause
    )
  })

  comparison <- reactive({
    # Changing sources can invalidate the previous preview before upload
    # completes. Keep the prompt in the status area, out of plot errors.
    res <- req(synergyResults())
    compare_models(res, clamp_num(input$comparisonTolerance, 0, 100, 0))
  })
  output$comparisonStatus <- renderText({
    if (is.null(synergyResults())) return("Choose a checkerboard under Data upload.")
    comparison_note(comparison())
  })
  output$comparisonSummary <- renderTable(comparison()$summary, digits = 2)
  output$comparisonWells <- renderTable(comparison()$wells, digits = 3, striped = TRUE)

  figureOptions <- reactive({
    shiny::validate(need(length(input$figureModels) >= 2, "Choose at least two score panels."),
                    need(nchar(input$figureTitle) <= 120, "Limit the title to 120 characters."))
    figure_settings(input$figureModels, as.integer(clamp_num(input$figureColumns, 1, 3, 3)),
      input$figureTitle, input$figurePalette, isTRUE(input$figureNumbers), isTRUE(input$figureHighlight),
      isTRUE(input$flipDataX), isTRUE(input$flipDataY), clamp_num(input$panelSize, 3, 6, 3.5))
  })
  figure <- reactive({
    cmp <- comparison()
    comparison_figure(synergyResults(), cmp, figureOptions())
  })
  preview <- reactive(figure_uri(figure()))
  output$figureReady <- reactive({
    identical(input$tabs1, "Compare models") && !published$growth_only() &&
      isTRUE(tryCatch(nzchar(preview()), error = function(e) FALSE))
  })
  outputOptions(output, "figureReady", suspendWhenHidden = FALSE)
  output$figurePreview <- renderUI({
    tags$img(src = preview(), alt = paste("Score heatmaps for", paste(figureOptions()$models, collapse = ", ")),
             style = "width:100%; height:auto; margin:12px 0")
  })
  # Build additional report plots on demand, reusing the preview on download.
  reportVisuals <- reactive(report_visuals(req(synergyResults()), figureOptions()))
  output$reportPreview <- renderUI({
    req(isTRUE(input$showReportPlots))
    reportVisuals()
  })
  figureDownload <- function(format, mime) {
    downloadHandler(
      filename = function() paste0("CheckerBoardR_panels.", format),
      content = function(file) write_figure(figure(), file, format),
      contentType = mime)
  }
  output$downloadFigureSVG <- figureDownload("svg", "image/svg+xml")
  output$downloadFigurePDF <- figureDownload("pdf", "application/pdf")
  output$downloadReport <- downloadHandler(
    filename = function() "CheckerBoardR_report.html", contentType = "text/html",
    content = function(file) {
      res <- req(synergyResults())
      src <- switch(input$dataInput,
        "1" = list(label = paste("Bundled sample", SAMPLE_FILES[[input$sampleData]])),
        "2" = list(label = "Uploaded measurements"),
        "3" = list(label = "Pasted measurements"),
        "4" = {
          entry <- published$record()
          list(label = paste(entry$model, entry$endpoint, sep = " · "), id = entry$id,
               paper = entry$paper, edited = published$edited())
        })
      snapshot <- analysis_input(analysisMatrices(), res, res$settings, src, figureOptions(), comparison()$tolerance)
      write_analysis_report(file, res, comparison(), preview(), snapshot, reportVisuals())
    }
  )

  output$downloadMatrixCSV <- downloadHandler(
    filename = function() paste0("CheckerboardR_score_reference_matrices_", Sys.Date(), ".csv"),
    content = function(file) {
      write.csv(build_matrix_export(synergyResults()), file, row.names = FALSE, na = "")
    },
    contentType = "text/csv"
  )
  
  # *** Handle publication EPS Download ***
  output$downloadPlotEPS <- downloadHandler(
    filename = function() { paste0('Checkerboard_Synergy_', input$synergyModel, '.eps') },
    content = function(file) {
      res <- synergyResults()
      if (is.null(res)) return(NULL)
      
      w <- if (isTRUE(input$plotSize)) clamp_num(input$myWidth, 200, 2400, 750) / 72 else 750 / 72
      h <- if (isTRUE(input$plotSize)) clamp_num(input$myHeight, 200, 2400, 550) / 72 else 550 / 72
      
      grDevices::cairo_ps(file, onefile = FALSE, width = w, height = h)
      if (input$plotEngine == "2d_ggplot") {
        p <- ggplot_synergy_heatmap(res, input$synergyModel, input$myOrientation, input$themePreset, input$myTitle,
                                    flip_x = isTRUE(input$flipDataX), flip_y = isTRUE(input$flipDataY),
                                    flip_z = isTRUE(input$flipDataZ), value_type = input$plotValue,
                                    uncertainty_display = input$uncertaintyDisplay)
        print(p)
      } else if (input$plotEngine == "1d_curves") {
        p <- ggplot_single_agent_fits(res, input$themePreset)
        print(p)
      } else if (input$plotEngine == "2d_isobologram") {
        p <- ggplot_isobologram(res, input$themePreset, input$myTitle,
                                flip_x = isTRUE(input$flipDataX), flip_y = isTRUE(input$flipDataY))
        print(p)
      } else {
        raw_plot(res, input$synergyModel, theme_preset = input$themePreset,
                 theta = input$plotlyTheta, phi = input$plotlyPhi,
                 flip_x = isTRUE(input$flipDataX), flip_y = isTRUE(input$flipDataY),
                 flip_z = isTRUE(input$flipDataZ), value_type = input$plotValue)
      }
      dev.off()
    },
    contentType = 'application/postscript'
  )
  
  # *** Handle publication PDF Download ***
  output$downloadPlotPDF <- downloadHandler(
    filename = function() { paste0('Checkerboard_Synergy_', input$synergyModel, '.pdf') },
    content = function(file) {
      res <- synergyResults()
      if (is.null(res)) return(NULL)
      
      w <- if (isTRUE(input$plotSize)) clamp_num(input$myWidth, 200, 2400, 750) / 72 else 750 / 72
      h <- if (isTRUE(input$plotSize)) clamp_num(input$myHeight, 200, 2400, 550) / 72 else 550 / 72
      
      grDevices::cairo_pdf(file, onefile = TRUE, width = w, height = h)
      if (input$plotEngine == "2d_ggplot") {
        p <- ggplot_synergy_heatmap(res, input$synergyModel, input$myOrientation, input$themePreset, input$myTitle,
                                    flip_x = isTRUE(input$flipDataX), flip_y = isTRUE(input$flipDataY),
                                    flip_z = isTRUE(input$flipDataZ), value_type = input$plotValue,
                                    uncertainty_display = input$uncertaintyDisplay)
        print(p)
      } else if (input$plotEngine == "1d_curves") {
        p <- ggplot_single_agent_fits(res, input$themePreset)
        print(p)
      } else if (input$plotEngine == "2d_isobologram") {
        p <- ggplot_isobologram(res, input$themePreset, input$myTitle,
                                flip_x = isTRUE(input$flipDataX), flip_y = isTRUE(input$flipDataY))
        print(p)
      } else {
        raw_plot(res, input$synergyModel, theme_preset = input$themePreset,
                 theta = input$plotlyTheta, phi = input$plotlyPhi,
                 flip_x = isTRUE(input$flipDataX), flip_y = isTRUE(input$flipDataY),
                 flip_z = isTRUE(input$flipDataZ), value_type = input$plotValue)
      }
      dev.off()
    },
    contentType = 'application/pdf'
  )
  
  # *** Handle publication SVG Download ***
  output$downloadPlotSVG <- downloadHandler(
    filename = function() { paste0('Checkerboard_Synergy_', input$synergyModel, '.svg') },
    content = function(file) {
      res <- synergyResults()
      if (is.null(res)) return(NULL)
      
      w <- if (isTRUE(input$plotSize)) clamp_num(input$myWidth, 200, 2400, 750) / 72 else 750 / 72
      h <- if (isTRUE(input$plotSize)) clamp_num(input$myHeight, 200, 2400, 550) / 72 else 550 / 72
      
      svg(file, width = w, height = h)
      if (input$plotEngine == "2d_ggplot") {
        p <- ggplot_synergy_heatmap(res, input$synergyModel, input$myOrientation, input$themePreset, input$myTitle,
                                    flip_x = isTRUE(input$flipDataX), flip_y = isTRUE(input$flipDataY),
                                    flip_z = isTRUE(input$flipDataZ), value_type = input$plotValue,
                                    uncertainty_display = input$uncertaintyDisplay)
        print(p)
      } else if (input$plotEngine == "1d_curves") {
        p <- ggplot_single_agent_fits(res, input$themePreset)
        print(p)
      } else if (input$plotEngine == "2d_isobologram") {
        p <- ggplot_isobologram(res, input$themePreset, input$myTitle,
                                flip_x = isTRUE(input$flipDataX), flip_y = isTRUE(input$flipDataY))
        print(p)
      } else {
        raw_plot(res, input$synergyModel, theme_preset = input$themePreset,
                 theta = input$plotlyTheta, phi = input$plotlyPhi,
                 flip_x = isTRUE(input$flipDataX), flip_y = isTRUE(input$flipDataY),
                 flip_z = isTRUE(input$flipDataZ), value_type = input$plotValue)
      }
      dev.off()
    },
    contentType = 'image/svg'
  )
  
})
