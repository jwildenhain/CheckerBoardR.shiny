# The immutable registry is shared by workers. A session only reads its requested CSV.
catalogue_records <- jsonlite::fromJSON("www/catalogue/records.json", simplifyVector = FALSE)
names(catalogue_records) <- vapply(catalogue_records, `[[`, character(1), "id")

published_example <- function(input, output, session) {
  record <- reactiveVal(NULL)
  original <- reactive({
    id <- req(record())$id
    read.csv(file.path("www", "catalogue", "matrices", paste0(id, ".csv")),
             row.names = 1, check.names = FALSE, fileEncoding = "UTF-8")
  })
  edits <- reactiveVal(NULL)
  current <- reactive(if (is.null(edits())) original() else edits())

  observeEvent(session$clientData$url_search, {
    id <- parseQueryString(session$clientData$url_search)$example
    if (is.null(id)) return()
    if (length(id) != 1 || !id %in% names(catalogue_records)) {
      showNotification("Unknown published example. Choose one from the catalogue.", duration = NULL)
      return()
    }
    entry <- catalogue_records[[id]]
    record(entry)
    updateRadioButtons(session, "dataInput",
      choices = c("Sample Data" = 1, "Upload File" = 2, "Paste Data" = 3, "Published example" = 4),
      selected = "4")
    updateRadioButtons(session, "dataType", selected = entry$kind)
    updateTabsetPanel(session, "tabs1", selected = "Data visualization")
  }, once = TRUE)

  output$publishedEditor <- renderUI({
    entry <- req(record())
    df <- current()
    body_rows <- lapply(seq_len(nrow(df)), function(i) {
      cells <- lapply(seq_len(ncol(df)), function(j) {
        tags$td(tags$input(type = "number", step = "any", required = NA,
          value = sprintf("%.16g", df[i, j]),
          `aria-label` = paste(entry$a, names(df)[j], entry$b, rownames(df)[i])))
      })
      tags$tr(tags$th(scope = "row", rownames(df)[i]), cells)
    })
    tagList(
      h4(paste(entry$a, "×", entry$b, "·", entry$model)),
      p(entry$endpoint, " · ", tags$a(href = paste0("catalogue/", entry$id, ".html"), "Study and source data")),
      tags$details(id = "published-editor",
        tags$summary("Edit measurements"),
        p("Columns show ", entry$a, " and rows show ", entry$b, ". Apply changes to recalculate this session’s plots."),
        div(style = "overflow-x:auto", tags$table(class = "table table-condensed",
          tags$thead(tags$tr(tags$th(scope = "col", entry$unit),
            lapply(names(df), function(x) tags$th(scope = "col", x)))),
          tags$tbody(body_rows))),
        tags$button(type = "button", class = "btn btn-primary", id = "apply-published", "Apply changes"),
        actionButton("resetPublished", "Restore published values"),
        downloadButton("downloadPublished", "Download current CSV")
      ),
      tags$p(role = "status", if (is.null(edits())) "Published measurements" else "Session edits applied")
    )
  })
  observeEvent(input$publishedValues, {
    values <- input$publishedValues
    df <- original()
    if (!is.numeric(values) || length(values) != nrow(df) * ncol(df) ||
        any(!is.finite(values)) || (record()$kind == "viability" && values[1] <= 0)) {
      showNotification("Enter a finite number in every well and a positive viability control.", type = "error")
      return()
    }
    df[] <- as.data.frame(matrix(values, nrow = nrow(df), byrow = TRUE))
    edits(df)
  })
  observeEvent(input$resetPublished, {
    # Force a re-render even when the user has only unsubmitted edits.
    edits(NULL)
    session$sendCustomMessage("published-reset", list())
  })
  output$downloadPublished <- downloadHandler(
    filename = function() paste0(req(record())$id, ".csv"),
    content = function(file) write.csv(current(), file, fileEncoding = "UTF-8"))
  list(record = record, current = current)
}
