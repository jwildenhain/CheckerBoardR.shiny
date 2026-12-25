#
# ui.R
# Beautiful, premium glassmorphic user interface for CheckerBoardR.shiny.
# Highly interactive controls for robust synergy calculation models.
#

library(shiny)
library(plotly)

chemgrid_citation <- function(id) {
  doi <- "https://doi.org/10.1038/sdata.2016.95"
  div(class = "methods-box", style = "margin: 16px 0;",
      div(class = "methods-header",
          strong("If you use CheckerBoardR in your research, please cite the ChemGRID paper."),
          tags$span(class = "copy-wrap",
                    tags$button(type = "button", class = "btn btn-default", command = "--copy",
                                commandfor = id, "Copy citation"),
                    tags$span(class = "copy-tip", role = "status"))),
      p(id = id, style = "margin:0; overflow-wrap:anywhere;",
        "Wildenhain J et al. Systematic chemical-genetic and chemical-chemical interaction datasets for prediction of compound synergism. ",
        tags$em("Scientific Data"), " 3, 160095 (2016). ",
        tags$a(href = doi, target = "_blank", rel = "noopener", doi)))
}

sample_download_choice <- function(description, output_id, filename) {
  tagList(
    description, " (",
    tags$span(
      class = "sample-file-link-wrap",
      onclick = paste(
        "event.stopPropagation();",
        "if (event.target.classList.contains('shiny-download-link') &&",
        "!event.target.getAttribute('href')) event.preventDefault();"
      ),
      downloadLink(output_id, filename, class = "sample-file-link")
    ),
    ")"
  )
}

shinyUI(fluidPage(
  style = "padding: 30px; max-width: 1400px; margin: 0 auto;",
  
  # Include modern typography and high-end visual stylesheets
  tags$head(
    tags$link(rel = "stylesheet", href = "plotly-loading.css"),
    tags$script(src = "plotly-loading.js", defer = NA),
    tags$script(src = "catalogue/editor.js", defer = NA),
    tags$script(src = "copy-methods.js", defer = NA),
    tags$style("#published-editor { margin: 10px 0; } #published-editor summary { cursor:pointer; font-weight:600; } #published-editor input { width:8.5em; } .quickstart-links { list-style:none; padding:0; margin:14px 0 0; display:grid; gap:10px; } .quickstart-links a { display:block; padding:10px 12px; border-radius:10px; background:rgba(255,255,255,0.92); border:1px solid #cbd5e1; color:#0f172a; font-weight:600; text-decoration:none; transition:border-color 0.15s ease, background 0.15s ease; } .quickstart-links a:hover, .quickstart-links a:focus-visible { border-color:#0284c7; background:#f0f9ff; color:#0369a1; } .quickstart-links small { display:block; font-weight:400; color:#475569; margin-top:2px; } .methods-box { background:#f8fafc; border:1px solid #cbd5e1; border-radius:12px; padding:16px; } .methods-header { display:flex; flex-wrap:wrap; align-items:center; justify-content:space-between; gap:10px; margin-bottom:10px; } .copy-wrap { display:inline-flex; align-items:center; gap:8px; } .copy-methods-btn { min-inline-size:44px; min-block-size:38px; padding:6px 14px; border-radius:8px; border:1px solid #0284c7; background:#0284c7; color:#ffffff; font-weight:600; cursor:pointer; } .copy-methods-btn:hover, .copy-methods-btn:focus-visible { background:#0369a1; outline:2px solid #0284c7; outline-offset:2px; } .copy-tip { font-size:13px; font-weight:600; color:#047857; opacity:0; transition:opacity 0.18s ease; } .copy-methods-btn[data-copied] + .copy-tip { opacity:1; color:#047857; } .copy-methods-btn[data-failed] + .copy-tip { opacity:1; color:#b91c1c; } #methodsSnippet { white-space:pre-wrap; word-break:normal; overflow-wrap:break-word; font-family:inherit; margin:0; font-size:13.5px; line-height:1.55; color:#1e293b; background:#ffffff; border:1px solid #e2e8f0; border-radius:8px; padding:12px; } @media (prefers-reduced-motion: reduce) { .copy-tip, .quickstart-links a { transition:none; } }"),
    tags$title("CheckerboardR — Free Drug Combination Synergy & Antagonism Calculator"),
    tags$meta(
      name = "description",
      content = paste(
        "Free online checkerboard assay analysis for drug-combination synergy and antagonism.",
        "Upload dose matrices and calculate FICI, HSA, Bliss, Loewe, ZIP and consensus interactions with publication-ready heatmaps."
      )
    ),
    tags$meta(
      name = "keywords",
      content = "checkerboard assay, drug synergy calculator, FICI calculator, fractional inhibitory concentration index, antibiotic synergy, antifungal synergy, cancer drug combinations, Bliss synergy, Loewe additivity, ZIP synergy, HSA, antagonism"
    ),
    tags$meta(name = "robots", content = "index, follow, max-image-preview:large"),
    tags$link(rel = "canonical", href = "https://checkerboardr.chemgrid.org/"),
    tags$meta(property = "og:type", content = "website"),
    tags$meta(property = "og:site_name", content = "CheckerboardR"),
    tags$meta(property = "og:title", content = "CheckerboardR — Drug Combination Synergy Calculator"),
    tags$meta(
      property = "og:description",
      content = "Analyze drug combinations and calculate FICI, HSA, Bliss, Loewe, ZIP and consensus interactions from checkerboard dose matrices."
    ),
    tags$meta(property = "og:url", content = "https://checkerboardr.chemgrid.org/"),
    tags$meta(property = "og:image", content = "https://checkerboardr.chemgrid.org/checkerboardr-synergy-heatmap.png"),
    tags$meta(property = "og:image:alt", content = "Interactive three-dimensional drug combination synergy surface generated by CheckerboardR"),
    tags$meta(name = "twitter:card", content = "summary_large_image"),
    tags$meta(name = "twitter:title", content = "CheckerboardR — Drug Combination Synergy Calculator"),
    tags$meta(name = "twitter:description", content = "Free checkerboard assay analysis with HSA, Bliss, Loewe, ZIP and consensus models."),
    tags$meta(name = "twitter:image", content = "https://checkerboardr.chemgrid.org/checkerboardr-synergy-heatmap.png"),
    tags$script(
      type = "application/ld+json",
      HTML(paste0(
        '{"@context":"https://schema.org","@type":"WebApplication",',
        '"name":"CheckerboardR","alternateName":"CheckerBoardR.shiny",',
        '"url":"https://checkerboardr.chemgrid.org/",',
        '"description":"Analyze antibiotic, antifungal and cancer drug combinations with FICI, HSA, Bliss, Loewe, ZIP and consensus checkerboard calculations.",',
        '"applicationCategory":"ScientificApplication","operatingSystem":"Web",',
        '"softwareVersion":"2.2.0",',
        '"image":"https://checkerboardr.chemgrid.org/checkerboardr-synergy-heatmap.png",',
        '"isAccessibleForFree":true,',
        '"offers":{"@type":"Offer","price":"0","priceCurrency":"USD"},',
        '"creator":{"@type":"Organization","name":"ChemGrid"},',
        '"isPartOf":{"@type":"WebSite","name":"ChemGrid","url":"https://chemgrid.org/"},',
        '"codeRepository":"https://github.com/jwildenhain/CheckerBoardR.shiny",',
        '"featureList":["Checkerboard assay analysis","Fractional inhibitory concentration index (FICI)","Antibiotic and antifungal combination analysis","Cancer drug combination analysis","HSA synergy","Bliss independence","Loewe additivity","ZIP synergy","Consensus scoring","Publication-ready heatmaps"]}'
      ))
    ),
    tags$link(
      rel = "icon",
      href = paste0(
        "data:image/svg+xml,%3Csvg xmlns='http://www.w3.org/2000/svg' viewBox='0 0 32 32'%3E",
        "%3Crect width='32' height='32' rx='7' fill='%230284c7'/%3E",
        "%3Cpath d='M7 7h9v9H7zm9 9h9v9h-9z' fill='white'/%3E%3C/svg%3E"
      )
    ),
    tags$script(src = "checkerboard-analytics.js?v=2", defer = NA),
    tags$style(HTML("
      /* Premium Light Blue Bootstrap Styling */
      body, h1, h2, h3, h4, h5, h6, .shiny-text-output, label {
        font-family: 'Outfit', 'Inter', sans-serif !important;
      }
      
      body {
        background: linear-gradient(135deg, #f0f7ff 0%, #f8fafc 100%);
        background-attachment: fixed;
        min-height: 100vh;
      }
      
      .header-bar {
        display: flex;
        align-items: center;
        justify-content: space-between;
        background: rgba(255, 255, 255, 0.7);
        backdrop-filter: blur(20px);
        -webkit-backdrop-filter: blur(20px);
        border: 1px solid rgba(255, 255, 255, 0.4);
        padding: 18px 28px;
        border-radius: 20px;
        margin-top: 10px;
        margin-bottom: 28px;
        box-shadow: 0 10px 30px rgba(0, 0, 0, 0.04);
      }
      
      .header-bar h1 {
        font-size: 26px;
        font-weight: 700;
        margin: 0;
        background: linear-gradient(135deg, #0f172a 0%, #0369a1 100%);
        -webkit-background-clip: text;
        -webkit-text-fill-color: transparent;
        display: flex;
        align-items: baseline;
        gap: 12px;
      }
      
      .header-bar .subtitle {
        font-size: 15px;
        font-weight: 400;
        color: #64748b;
        -webkit-text-fill-color: #64748b;
      }
      
      .version-badge {
        background: linear-gradient(135deg, #0ea5e9 0%, #0284c7 100%);
        color: white;
        font-size: 12px;
        font-weight: 600;
        padding: 4px 12px;
        border-radius: 99px;
        box-shadow: 0 4px 10px rgba(14, 165, 233, 0.2);
      }
      
      label.radio { display: inline-block; }
      .radio input[type=\"radio\"] { float: none; }
      
      /* Glassmorphism Sidebar */
      .well {
        background: rgba(255, 255, 255, 0.7) !important;
        backdrop-filter: blur(16px) !important;
        -webkit-backdrop-filter: blur(16px) !important;
        border: 1px solid rgba(255, 255, 255, 0.5) !important;
        border-radius: 20px !important;
        box-shadow: 0 15px 35px rgba(15, 23, 42, 0.04) !important;
        padding: 24px !important;
        margin-bottom: 24px;
      }
      
      .tab-content {
        padding: 28px !important;
        background: #ffffff !important;
        border: 1px solid rgba(226, 232, 240, 0.8) !important;
        border-top: none !important;
        border-radius: 0 0 24px 24px !important;
        box-shadow: 0 20px 40px rgba(15, 23, 42, 0.04) !important;
      }
      
      /* Navigation Tabs Modernization */
      .nav-tabs {
        border-bottom: 2px solid #e2e8f0 !important;
        margin-bottom: 24px !important;
        display: flex;
        gap: 6px;
      }
      
      .nav-tabs > li {
        margin-bottom: -2px !important;
      }
      
      .nav-tabs > li > a {
        border: none !important;
        border-radius: 12px 12px 0 0 !important;
        padding: 10px 18px !important;
        color: #64748b !important;
        font-weight: 600 !important;
        background: transparent !important;
        transition: all 0.25s ease !important;
        font-size: 14.5px !important;
      }
      
      .nav-tabs > li > a:hover {
        color: #0f172a !important;
        background: rgba(14, 165, 233, 0.05) !important;
      }
      
      .nav-tabs > li.active > a, 
      .nav-tabs > li.active > a:focus, 
      .nav-tabs > li.active > a:hover {
        color: #ffffff !important;
        background: linear-gradient(135deg, #0ea5e9 0%, #0284c7 100%) !important;
        box-shadow: 0 8px 20px rgba(14, 165, 233, 0.2) !important;
      }
      
      /* Form Controls */
      .form-control, input[type=\"text\"], input[type=\"number\"], select, textarea {
        background: rgba(255, 255, 255, 0.9) !important;
        border: 1px solid #cbd5e1 !important;
        border-radius: 10px !important;
        padding: 8px 12px !important;
        font-size: 14px !important;
        transition: all 0.2s ease-in-out !important;
        box-shadow: inset 0 2px 4px rgba(0, 0, 0, 0.02) !important;
        color: #1e293b !important;
      }
      
      .form-control:focus, input[type=\"text\"]:focus, input[type=\"number\"]:focus, select:focus, textarea:focus {
        border-color: #0ea5e9 !important;
        box-shadow: 0 0 0 4px rgba(14, 165, 233, 0.15), inset 0 2px 4px rgba(0, 0, 0, 0.02) !important;
        outline: none !important;
      }
      
      label {
        font-weight: 600 !important;
        color: #334155 !important;
        font-size: 13.5px !important;
        margin-bottom: 6px !important;
      }
      
      /* Premium Selectize overrides to match style */
      .selectize-control .selectize-input {
        background: rgba(255, 255, 255, 0.9) !important;
        border: 1px solid #cbd5e1 !important;
        border-radius: 10px !important;
        padding: 6px 12px !important;
        font-size: 14px !important;
        transition: all 0.2s ease-in-out !important;
        box-shadow: inset 0 2px 4px rgba(0, 0, 0, 0.02) !important;
        color: #1e293b !important;
        height: 34px !important;
        min-height: 34px !important;
        line-height: 20px !important;
        box-sizing: border-box !important;
      }
      
      .selectize-control .selectize-input.focus {
        border-color: #0ea5e9 !important;
        box-shadow: 0 0 0 4px rgba(14, 165, 233, 0.15), inset 0 2px 4px rgba(0, 0, 0, 0.02) !important;
        outline: none !important;
        border-radius: 10px !important;
      }
      
      .selectize-dropdown {
        border-radius: 12px !important;
        border: 1px solid rgba(0, 0, 0, 0.05) !important;
        box-shadow: 0 10px 25px rgba(15, 23, 42, 0.08) !important;
        overflow: hidden !important;
        background: #ffffff !important;
        padding: 6px 0 !important;
      }
      
      .selectize-dropdown .selected {
        background: linear-gradient(135deg, #0ea5e9 0%, #0284c7 100%) !important;
        color: white !important;
        font-weight: 600 !important;
      }
      
      .selectize-dropdown .active {
        background: rgba(14, 165, 233, 0.08) !important;
        color: #0284c7 !important;
        font-weight: 500 !important;
      }
      
      /* Stylish Buttons */
      .btn-primary, .btn-default, .action-button {
        background: linear-gradient(135deg, #0ea5e9 0%, #0284c7 100%) !important;
        color: #ffffff !important;
        border: none !important;
        border-radius: 12px !important;
        padding: 10px 18px !important;
        font-weight: 600 !important;
        font-size: 13.5px !important;
        box-shadow: 0 4px 14px rgba(14, 165, 233, 0.3) !important;
        transition: all 0.25s cubic-bezier(0.4, 0, 0.2, 1) !important;
        margin-bottom: 5px;
      }
      
      .btn-primary:hover, .btn-default:hover, .action-button:hover {
        background: linear-gradient(135deg, #0284c7 0%, #0369a1 100%) !important;
        color: #ffffff !important;
        transform: translateY(-1.5px) !important;
        box-shadow: 0 6px 20px rgba(14, 165, 233, 0.4) !important;
      }
      
      .btn-primary:active, .btn-default:active, .action-button:active {
        transform: translateY(0.5px) !important;
      }
      
      /* Accent download buttons */
      .shiny-download-link {
        background: linear-gradient(135deg, #ec4899 0%, #db2777 100%) !important;
        border: none !important;
        border-radius: 12px !important;
        color: #ffffff !important;
        font-weight: 600 !important;
        padding: 10px 16px !important;
        display: inline-block;
        margin-right: 8px;
        margin-bottom: 12px;
        transition: all 0.25s cubic-bezier(0.4, 0, 0.2, 1) !important;
        box-shadow: 0 4px 14px rgba(236, 72, 153, 0.3) !important;
      }
      
      .shiny-download-link:hover {
        background: linear-gradient(135deg, #db2777 0%, #be185d 100%) !important;
        transform: translateY(-1.5px) !important;
        box-shadow: 0 6px 20px rgba(236, 72, 153, 0.5) !important;
        color: #ffffff !important;
        text-decoration: none !important;
      }

      /* Inline sample filenames remain links without inheriting export-button styling. */
      .sample-file-link-wrap { display: inline; }
      .sample-file-link.shiny-download-link,
      .sample-file-link.shiny-download-link:hover {
        display: inline !important;
        background: transparent !important;
        color: #0284c7 !important;
        border: none !important;
        border-radius: 0 !important;
        padding: 0 !important;
        margin: 0 !important;
        box-shadow: none !important;
        transform: none !important;
        font-weight: 700 !important;
        text-decoration: underline !important;
      }
      
      /* Card Layout for Tables & Previews */
      .table-card {
        background: #ffffff !important;
        border-radius: 20px !important;
        padding: 24px !important;
        box-shadow: 0 10px 30px rgba(15, 23, 42, 0.03) !important;
        border: 1px solid rgba(226, 232, 240, 0.8) !important;
        margin-top: 15px;
      }
      
      .table-card table {
        width: 100%;
        border-collapse: separate;
        border-spacing: 0;
        margin-top: 12px;
      }
      
      .table-card th {
        background: #f8fafc;
        color: #475569;
        font-weight: 700;
        text-transform: uppercase;
        font-size: 11px;
        letter-spacing: 0.05em;
        padding: 12px 16px;
        border-bottom: 2px solid #e2e8f0;
      }
      
      .table-card td {
        padding: 12px 16px;
        border-bottom: 1px solid #f1f5f9;
        color: #334155;
        font-size: 13.5px;
      }
      
      .table-card tr:last-child td {
        border-bottom: none;
      }
      
      h4 {
        font-size: 18px !important;
        font-weight: 700 !important;
        color: #0f172a !important;
        margin-top: 0 !important;
        margin-bottom: 16px !important;
      }
      
      h5 {
        font-size: 15px !important;
        font-weight: 600 !important;
        color: #1e293b !important;
        margin-top: 18px !important;
        margin-bottom: 10px !important;
      }
      
      p {
        color: #475569 !important;
        line-height: 1.6 !important;
        font-size: 14px !important;
      }
      
      /* Custom radio buttons and checkbox spacing */
      .checkbox, .radio {
        margin-top: 12px;
        margin-bottom: 12px;
      }
      
      /* Dynamic layout details */
      .shiny-plot-output {
        border-radius: 16px;
        overflow: hidden;
      }
      
      /* Prevent custom input[type='text'] styles from bloating the selectize inline search box */
      .selectize-control .selectize-input > input[type='text'] {
        background: transparent !important;
        border: none !important;
        box-shadow: none !important;
        padding: 0 !important;
        margin: 0 !important;
        height: auto !important;
        min-height: 0 !important;
        line-height: inherit !important;
        box-sizing: border-box !important;
      }
      
      /* Beautiful custom sliders matching premium light blue theme */
      .irs-bar {
        background: linear-gradient(90deg, #0ea5e9 0%, #0284c7 100%) !important;
        border-top: 1px solid #0284c7 !important;
        border-bottom: 1px solid #0284c7 !important;
        height: 8px !important;
      }
      .irs-single {
        background: #0284c7 !important;
        font-weight: 600 !important;
        border-radius: 6px !important;
      }
      .irs-slider {
        background: #f8fafc !important;
        border: 2px solid #0284c7 !important;
        box-shadow: 0 4px 8px rgba(0,0,0,0.1) !important;
        width: 18px !important;
        height: 18px !important;
        border-radius: 99px !important;
      }
      .irs-line {
        height: 8px !important;
        border-radius: 4px !important;
      }
    "))
  ),
  
  # Page Header Banner
  div(
    class = "header-bar",
    h1("CheckerboardR", span("Analyze drug combinations and perform checkerboard synergy calculations", class = "subtitle")),
    span("v2.2.0", class = "version-badge")
  ),
  
  sidebarLayout(
    sidebarPanel(
      # Quick-start panel on About, News, and FAQ tabs (prevents empty sidebar on first load)
      conditionalPanel(
        condition = "input.tabs1 != 'Data upload' && input.tabs1 != 'Data visualization' && input.tabs1 != 'Compare models'",
        h4("Quick Start"),
        p(style = "font-size:13.5px; color:#475569; margin-bottom:14px;",
          "Jump straight into a preloaded synergy matrix, run a fast FICI check, or browse 422 catalogue datasets."),
        actionButton("launchVisualization", "Open Live Synergy Plot →",
                     class = "btn btn-primary",
                     style = "width:100%; font-weight:600; padding:10px 14px; border-radius:10px; background:linear-gradient(135deg,#0ea5e9,#0284c7); border:none;"),
        tags$ul(
          class = "quickstart-links",
          tags$li(tags$a(href = "catalogue/index.html",
                         "Published Checkerboards (422)",
                         tags$small("Search yeast & cancer drug pairs from 6 studies and archives"))),
          tags$li(tags$a(href = "fici-calculator.html",
                         "Instant FICI Quick Calculator",
                         tags$small("Zero-wait ΣFIC calculation for MIC pairs"))),
          tags$li(tags$a(href = "checkerboard-synergy-guide.html",
                         "Checkerboard Synergy Guide",
                         tags$small("How to interpret FICI, HSA, Bliss, Loewe & ZIP"))),
          tags$li(tags$a(href = "https://github.com/jwildenhain/CheckerBoardR.shiny/wiki",
                         target = "_blank", rel = "noopener",
                         "Documentation & MCP Wiki",
                         tags$small("Algorithms, vector export, and AI assistant setup")))
        )
      ),
      conditionalPanel(
        condition = "input.tabs1 == 'Compare models' && !output.growthOnly",
        h4("Figure builder"),
        checkboxGroupInput("figureModels", "Score panels",
          choices = c("Bliss", "Loewe", "HSA", "ZIP", "Consensus"),
          selected = c("Bliss", "Loewe", "HSA"), inline = TRUE),
        textInput("figureTitle", "Figure title", placeholder = "Optional, up to 120 characters"),
        fluidRow(
          column(6, numericInput("figureColumns", "Columns", 3, min = 1, max = 3, step = 1)),
          column(6, numericInput("panelSize", "Panel size (in)", 3.5, min = 3, max = 6, step = .5))
        ),
        selectInput("figurePalette", "Negative to positive",
                    c("Blue to red" = "blue-red", "Purple to green" = "purple-green")),
        checkboxInput("figureNumbers", "Show scores where space permits", FALSE),
        checkboxInput("figureHighlight", "Outline opposite signs", TRUE),
        numericInput("comparisonTolerance", "Neutral range (± percentage points)", 0, min = 0, max = 100, step = .5),
        helpText("The comparison always uses Bliss, Loewe and HSA. Panel choices change the figure only."),
        helpText("Set fitting, axis labels and flips under Data visualization. Change normalization under Data upload.")
      ),
      # Controls for Data Upload Tab
      conditionalPanel(
        condition = "input.tabs1 == 'Data upload'",
        h4("Data Input Configuration"),
        p(tags$a(href = "catalogue/index.html", "Browse published checkerboards")),
        radioButtons("dataInput", "Source:", list("Sample Data" = 1, "Upload File" = 2, "Paste Data" = 3)),
        
        conditionalPanel(
          condition = "input.dataInput == '1'",
          radioButtons(
            "sampleData", "Sample Datasets:",
            choiceNames = list(
              sample_download_choice("Anti-fungal Screening", "downloadSample1", "testData3.tab"),
              sample_download_choice("Synthetic Anticancer Synergy Grid", "downloadSample2", "anticancer_synergy.tab"),
              sample_download_choice("Antagonistic Combination", "downloadSample3", "antagonism.csv"),
              sample_download_choice("Chemotherapy Grid", "downloadSample4", "paclitaxel_carboplatin.json"),
              sample_download_choice("Antifungal Grid", "downloadSample5", "fluconazole_voriconazole.xml"),
              sample_download_choice("Excel Spreadsheet Grid", "downloadSample6", "testData.xlsx")
            ),
            choiceValues = as.character(seq_len(6)),
            selected = "1"
          )
        ),
        
        conditionalPanel(
          condition = "input.dataInput == '2'",
          fileInput("upload", "Upload one matrix or matched replicate matrices:", multiple = TRUE,
                    accept = c(".csv", ".tab", ".tsv", ".txt")),
          helpText("Multiple files are analysed as independent replicates and must use identical concentration labels."),
          checkboxInput("fileHeader", "Header contains concentration levels", TRUE),
          radioButtons("fileSepDF", "Delimiter:", list("Comma (,)" = 1, "Tab (\\t)" = 2, "Semicolon (;)" = 3)),
          numericInput("bootstrapIterations", "Replicate bootstrap iterations:", value = 200, min = 20, max = 5000, step = 20)
        ),
        
        conditionalPanel(
          condition = "input.dataInput == '3'",
          h5("Paste matrix below (columns = Drug A, rows = Drug B):"),
          helpText("Include column doses in the first row. For row doses, leave the top-left cell empty or label it conc."),
          tags$textarea(id = "myData", rows = 8, cols = 30, ""),
          br(),
          actionButton('clearText_button', 'Clear Field'),
          radioButtons("fileSepP", "Separator:", list("Comma (,)" = 1, "Tab (\\t)" = 2, "Semicolon (;)" = 3))
        ),
        
        hr(),
        conditionalPanel(condition = "!output.growthOnly",
        h4("Data Preprocessing"),
        conditionalPanel(condition = "input.dataInput != 4", radioButtons("dataType", "Input Data Representation:",
                     list("Cell Viability / OD (requires control normalization)" = "viability",
                          "Normalized Inhibition / Cell Death percentage" = "inhibition"))),

        selectInput("baselineMethod", "Fitted baseline correction:",
                    choices = list("None (preserve current behaviour)" = "none",
                                   "Correct negative inhibition values only" = "negative",
                                   "Correct the full inhibition matrix" = "all")),

        numericInput("ficiEndpoint", "FICI inhibition endpoint (%):", value = 90,
                     min = 1, max = 100, step = 1),
        helpText("FICI uses the lowest tested single-agent concentrations and combination wells reaching this endpoint."),
        
        conditionalPanel(
          condition = "input.dataInput != 4 && input.dataType == 'viability'",
          h5("Control Well Coordinates:"),
          numericInput("ctrlRow", "Control Row (1-indexed):", value = 1, min = 1),
          numericInput("ctrlCol", "Control Column (1-indexed):", value = 1, min = 1)
        ))
      ),
      
      # Controls for Data Visualization Tab
      conditionalPanel(
        condition = "input.tabs1 == 'Data visualization' && output.growthOnly",
        h4("ChemGRID archive"),
        radioButtons("growthView", "Measured growth", c("Heatmap" = "heatmap", "3D surface" = "surface")),
        helpText("The plate is shown in original well order. Interaction models require a confirmed dose map."),
        tags$a(href = "catalogue/index.html?search=chemgrid&sort=surface&dir=desc", "Browse all 26 ChemGRID pairs")
      ),
      conditionalPanel(
        condition = "input.tabs1 == 'Data visualization' && !output.growthOnly",
        h4("Model & Algorithmic Choices"),
        selectInput("synergyModel", "Synergy Model Choice:",
                    choices = list("Bliss Independence" = "Bliss",
                                   "Highest Single Agent (HSA)" = "HSA",
                                   "Loewe Additivity" = "Loewe",
                                   "Zero Interaction Potency (ZIP)" = "ZIP",
                                   "Conservative Bliss/Loewe/HSA Consensus" = "Consensus",
                                   "Raw Input Data" = "Data")),

        selectInput("plotValue", "Matrix to visualize:",
                    choices = list("Synergy score" = "score", "Reference effect" = "reference",
                                   "Observed inhibition" = "observed")),

        selectInput("uncertaintyDisplay", "Replicate uncertainty labels:",
                    choices = list("None" = "none", "Mean ± SEM" = "sem", "Bootstrap 95% CI" = "ci")),
        
        conditionalPanel(
          condition = "input.synergyModel != 'Data'",
          radioButtons("myOrientation", "Biological Interpretation:",
                       list("Synergism (Positive Synergy = Red)" = "synergism",
                            "Antagonism (Antagonism = Blue)" = "antagonism"))
        ),
        
        checkboxInput("useFit", "Apply 4PL Hill Single-Agent Curve Fitting", TRUE),
        
        checkboxInput("flipDataX", "Flip data by X-axis (Drug A)", FALSE),
        checkboxInput("flipDataY", "Flip data by Y-axis (Drug B)", FALSE),
        checkboxInput("flipDataZ", "Invert 3D height or reverse heatmap colours", FALSE),
        
        hr(),
        h4("Visualization Engine"),
        selectInput("plotEngine", "Plotting Engine:",
                    choices = list("2D Heatmap (ggplot2 Contoured)" = "2d_ggplot",
                                   "3D Surface (Interactive Plotly)" = "3d_plotly",
                                   "1D Single-Agent Fit Curves" = "1d_curves",
                                   "2D Isobologram (MIC / Endpoint Contour)" = "2d_isobologram",
                                   "3D Static Fallback (Base R)" = "3d_base")),
        
        selectInput("themePreset", "Publication Style Theme:",
                    choices = list("Nature (Classic Grey)" = "Nature",
                                   "Science (High-Contrast White)" = "Science",
                                   "The Economist (Sleek Light Blue)" = "The Economist",
                                   "Financial Times (Warm Salmon)" = "Financial Times")),
        
        conditionalPanel(
          condition = "input.plotEngine == '3d_plotly' || input.plotEngine == '3d_base'",
          hr(),
          h4("3D Camera View Settings"),
          sliderInput("plotlyTheta", "3D Rotation (Azimuth):", min = 0, max = 360, value = 45),
          sliderInput("plotlyPhi", "3D Elevation (Altitude):", min = -90, max = 90, value = 30),
          sliderInput("plotlyZoom", "3D Zoom (Distance):", min = 0.5, max = 3.0, value = 1.8, step = 0.1)
        ),
        
        hr(),
        checkboxInput("labelsTitle", "Customize Labels & Title", FALSE),
        conditionalPanel(
          condition = "input.labelsTitle",
          textInput("myXlab", "X-axis Label (Drug A):", value = "Drug A"),
          textInput("myYlab", "Y-axis Label (Drug B):", value = "Drug B"),
          textInput("myTitle", "Custom Plot Title:", value = "")
        ),
        
        checkboxInput("plotSize", "Adjust Export Dimensions", FALSE),
        conditionalPanel(
          condition = "input.plotSize",
          numericInput("myHeight", "Height (pixels):", value = 550, min = 200),
          numericInput("myWidth", "Width (pixels):", value = 750, min = 200)
        )
      )
    ),
    
    mainPanel(
      tabsetPanel(
        tabPanel("About",
                 h3("Welcome to CheckerboardR Synergy Calculator"),
                 p("Analyze drug combinations and perform checkerboard synergy calculations. CheckerboardR accepts cell viability or optical density (OD) matrices and evaluates synergistic, indifferent, or antagonistic interactions for antibiotic, antifungal, and anticancer studies."),
                 p(tags$a(href = "catalogue/index.html", "Explore the 422-matrix published drug combination catalogue"),
                   " · ",
                   tags$a(href = "fici-calculator.html", "Instant FICI quick calculator"),
                   " · ",
                   tags$a(href = "checkerboard-synergy-guide.html", "Synergy interpretation guide")),
                 chemgrid_citation("aboutCitation"),
                 h4("Key Features"),
                 tags$ul(
                   tags$li("Calculates the fractional inhibitory concentration index (FICI/ΣFIC) at a selectable inhibition endpoint, alongside HSA, Bliss, Loewe, ZIP, and consensus response-surface models."),
                   tags$li("Zero-dependency robust single-agent 4-parameter logistic (4PL) Hill curve fitting with linear monotonic interpolation fallbacks."),
                   tags$li("Stunning interactive 3D WebGL visualizations via Plotly and high-resolution 2D contoured heatmaps using ggplot2."),
                   tags$li("Use Compare models to inspect disagreements, build multi-panel figures and save replayable reports."),
                   tags$li("Export vectors directly in EPS, PDF, and SVG formats matching styling guidelines from premier scientific journals.")
                 ),
                 h4("Data Preprocessing & Formats"),
                 p(HTML("The synergy engine requires a 2D grid matrix where the columns represent concentrations of <b>Drug A</b>, rows represent concentrations of <b>Drug B</b>, and the control coordinates (dose = 0) are located at index <code>[1,1]</code>. The tool normalizes inputs by dividing each cell by the control value to establish relative viability values in the range <code>[0, 1.2]</code>, and derives cell inhibition values via <code>1 - Viability</code>.<br><br>",
                        "To cater to automated workflows, CheckerboardR supports three data formats:<br>",
                        "• <b>Delimited Tables (Tab/CSV):</b> Standard text files with headers representing concentration levels.<br>",
                        "• <b>Structured JSON Schema:</b> Auto-decodable formats representing drug metadata, viability matrices, and visual presets.<br>",
                        "• <b>Structured XML Schema:</b> Strongly-typed tag structures mapping drug components, dose gradients, and settings.")),
                 br(),
                 h5("Academic & Formula References"),
                 p(HTML("Odds FC. <i>Synergy, antagonism, and what the chequerboard puts between them.</i> J Antimicrob Chemother. 2003;52(1):1. doi:10.1093/jac/dkg301.<br>"),
                   HTML("Hall MJ, Middleton RF, Westmacott D. <i>The fractional inhibitory concentration (FIC) index as a measure of synergy.</i> J Antimicrob Chemother. 1983;11(5):427-433. doi:10.1093/jac/11.5.427.<br>"),
                   HTML("Cuenca-Estrella M. <i>Combinations of antifungal agents in therapy—what value are they?</i> J Antimicrob Chemother. 2004;54(5):854-869. doi:10.1093/jac/dkh434.<br>"),
                   HTML("Holbeck SL, et al. <i>The National Cancer Institute ALMANAC: a comprehensive screening resource for the detection of anticancer drug pairs with enhanced therapeutic activity.</i> Cancer Res. 2017;77(13):3564-3576. doi:10.1158/0008-5472.CAN-17-0489.<br>"),
                   HTML("Ianevski A, Giri AK, Aittokallio T. <i>SynergyFinder 2.0: visual analytics of multi-drug combination synergies.</i> Nucleic Acids Res. 2020;48(W1):W488-W493. doi:10.1093/nar/gkaa216.<br>"),
                   HTML("Yadav B, et al. <i>Zero Interaction Potency (ZIP) model for drug combinations.</i> Comput Struct Biotechnol J. 2015;13:504-513."))
        ),
        
        tabPanel("Data upload", 
                 h4("Uploaded Matrix Preview"),
                 p("A preview of the first 100 rows/columns of your uploaded matrix is displayed below. Ensure column names and row names represent concentration levels:"),
                 div(style = "overflow-x: auto; background-color: #ffffff; border-radius: 12px; padding: 12px; border: 1px solid rgba(226, 232, 240, 0.8); box-shadow: 0 4px 10px rgba(15, 23, 42, 0.02);",
                     tableOutput("filetable")
                 )
        ),
        
        tabPanel("Data visualization",
                 conditionalPanel(condition = "input.dataInput == 4", uiOutput("publishedEditor")),
                 conditionalPanel(condition = "output.growthOnly", plotlyOutput("growthPlot", height = "540px")),
                 conditionalPanel(condition = "!output.growthOnly",
                 div(style = "margin-bottom: 20px;",
                     downloadButton("downloadPlotPDF", "Download PDF Vector"),
                     downloadButton("downloadPlotSVG", "Download SVG Vector"),
                     downloadButton("downloadPlotEPS", "Download EPS Vector"),
                     downloadButton("downloadMatrixCSV", "Export Score & Reference Matrices")
                 ),
                 
                 # Dynamic render UI depending on selection
                 conditionalPanel(
                   condition = "input.plotEngine == '3d_plotly'",
                   div(id = "plotly-container", `aria-busy` = "true",
                     div(id = "plotly-loading", role = "status", `aria-live` = "polite",
                       span(class = "plotly-loading-spinner", `aria-hidden` = "true"),
                       span(id = "plotly-loading-message", "Loading interactive 3D plot…")
                     ),
                     plotlyOutput("plotlyPlot", height = "550px")
                   )
                 ),
                 conditionalPanel(
                   condition = "input.plotEngine != '3d_plotly'",
                   plotOutput("ggplotPlot", height = "100%", width = "100%")
                 ),
                 
                 br(),
                 h4("Computed Synergy Summary Statistics"),
                 div(style = "overflow-x: auto; background-color: #ffffff; border-radius: 12px; padding: 12px; border: 1px solid rgba(226, 232, 240, 0.8); box-shadow: 0 4px 10px rgba(15, 23, 42, 0.02);",
                     tableOutput("checkerboardStatsTable")
                 ),
                 br(),
                 h4("Dose-pair Synergy Barometer"),
                 fluidRow(
                   column(6, selectInput("barometerA", "Drug A concentration:", choices = NULL)),
                   column(6, selectInput("barometerB", "Drug B concentration:", choices = NULL))
                 ),
                 plotOutput("barometerPlot", height = "330px"),
                 div(style = "overflow-x: auto; background-color: #ffffff; border-radius: 12px; padding: 12px; border: 1px solid rgba(226, 232, 240, 0.8);",
                     tableOutput("barometerTable")),
                 br(),
                 div(
                   class = "methods-box",
                   div(
                     class = "methods-header",
                     h4(style = "margin:0;", "Ready-to-Cite Methods Paragraph"),
                     tags$span(
                       class = "copy-wrap",
                       tags$button(
                         type = "button",
                         class = "copy-methods-btn",
                         command = "--copy",
                         commandfor = "methodsSnippet",
                         "Copy Methods Text"
                       ),
                       tags$span(class = "copy-tip", role = "status")
                     )
                   ),
                   textOutput("methodsSnippet", container = tags$pre)
                 )),
                 chemgrid_citation("resultsCitation")
        ),
        
        tabPanel("Compare models",
          conditionalPanel(condition = "output.growthOnly",
            h3("Dose map unavailable"),
            p("This archive grid has no verified dose map. Use Data visualization for measured growth.")),
          conditionalPanel(condition = "!output.growthOnly",
            h3("Compare interaction models"),
            p("Scores use percentage points (pp). Positive values indicate more inhibition than expected. ",
              "An outline marks wells with scores on both sides of the neutral range. This is a descriptive check."),
            div(class = "methods-box", role = "status", textOutput("comparisonStatus")),
            uiOutput("figurePreview"),
            conditionalPanel(condition = "output.figureReady",
              div(style = "display:flex; flex-wrap:wrap; gap:10px; margin:12px 0;",
                downloadButton("downloadFigureSVG", "Editable SVG"),
                downloadButton("downloadFigurePDF", "Vector PDF"),
                downloadButton("downloadReport", "Offline HTML report")),
              helpText("The report includes the 3D plots, dose responses, all input measurements, settings and calculated matrices. Review before sharing."),
              checkboxInput("showReportPlots", "Preview 3D surfaces and single-agent effects", FALSE),
              conditionalPanel(condition = "input.showReportPlots", uiOutput("reportPreview"))),
            h4("Combination wells"),
            p("Summary statistics exclude zero-dose rows and columns."),
            div(style = "overflow:auto", tableOutput("comparisonSummary")),
            h4("Dose pairs"),
            p("Wells with opposite signs appear first. Spread is the largest score minus the smallest. A limited Loewe estimate reached a response boundary."),
            div(style = "overflow:auto; max-height:420px", tableOutput("comparisonWells"))
          )
        ),
        tabPanel("News",
                 h4("News & Release Notes"),
                 h5("December 25, 2026 · Version 2.2.0"),
                 h4("Model comparison, vector figures and reports"),
                 p("Compare Bliss, Loewe and HSA well by well, build a figure with a shared colour scale and save a replayable offline HTML report with 3D surfaces and single-agent dose responses. Both MCP tools offer the same exports."),
                 p("Try the ", tags$a(href = "?example=cokol-rapamycin-tacrolimus-s-cerevisiae-by4741-dataset-rap-tac-txt", "rapamycin × tacrolimus example"),
                   " and open Compare models. See the ", tags$a(href = "https://github.com/jwildenhain/CheckerBoardR.shiny/wiki/Comparison-and-reports", "illustrated report guide"), "."),
                 h4("Six more ChemGRID growth grids"),
                 p("Explore 26 ChemGRID pairs with editable growth heatmaps and surfaces. The six additions passed a second check for isolated spikes and dips."),
                 h4("Corrected Cokol axes"),
                 p("Corrected the row and column assignments for 175 Cokol matrices using Supplementary Figure 1. Download fresh copies for dose-specific comparisons."),
                 h4("Corrected Loewe scores and dose labels"),
                 p(strong("Recalculate earlier Loewe and Consensus results before reporting them. "),
                   "The old solver could report synergy for an additive combination. The corrected solver uses the dose fractions of both agents. ",
                   "In the matrix CSV, ", code("Loewe_limited"), " flags wells where a response boundary prevented an exact solution."),
                 tags$ul(
                   tags$li("Heatmaps now match each SEM and confidence interval to its dose pair. Inverting the display preserves signed scores."),
                   tags$li("Isobolograms show the additivity line and shading only when both agents reach the selected endpoint alone."),
                   tags$li("Pasted grids retain row doses, scientific notation is recognized, and MCP preserves the units on each CSV axis."),
                   tags$li("Copy Methods Text names the selected matrix and summarizes its values on the fractional scale.")
                 ),
                 p(tags$a(href = "https://github.com/jwildenhain/CheckerBoardR.shiny/wiki/News-and-FAQ",
                          "See the worked example and guidance for earlier reports")),
                 h5("December 1, 2026"),
                 p("Explore ", tags$a(href = "catalogue/index.html", "422 published checkerboards"),
                   " including 26 ChemGRID archive grids. Search by drug or study, open a matrix, and edit a session copy. Restore published values at any time."),
                 br(),
                 h5("November 2, 2026"),
                 p(HTML("<b>v2.1.5 FICI & Scientific References Release:</b><br>",
                        "• Added endpoint-based fractional inhibitory concentration index (FICI/ΣFIC) calculations and CSV/MCP reporting.<br>",
                        "• Added a selectable inhibition endpoint with conservative synergy, indifference, and antagonism interpretation.<br>",
                        "• Expanded antibacterial, antifungal, and anticancer combination references and search descriptions.")),
                 br(),
                 h5("August 11, 2026"),
                 p(HTML("<b>v2.1.4 Search Visibility Release:</b><br>",
                        "• Added score, reference-effect, observed-response, and ZIP fitted-response matrix views.<br>",
                        "• Added matched-replicate SD, SEM, and bootstrap 95% confidence intervals, including labelled 2D heatmaps and full-precision CSV export.<br>",
                        "• Added conservative HSA/Bliss/Loewe Consensus analysis, dose-pair synergy barometers, and explicit fitted-baseline correction modes.<br>",
                        "• Replaced the duplicated anticancer example and normalized numeric-leading concentration labels across supported sample formats.<br>",
                        "• Made bundled sample filenames directly downloadable and derived Drug A/Drug B condition labels from underscore-separated filenames.<br>",
                        "• Added an editable Conditions metadata sheet to the Excel example and expanded numerical and Playwright regression coverage.")),
                 br(),
                 h5("May 31, 2026"),
                 p(HTML("<b>v1.1 Advanced Control & Performance Upgrade:</b><br>",
                        "• Integrated reactive 3D Camera View sliders directly into the sidebar to control azimuth, elevation, and zoom settings for reproducible plotly surfaces.<br>",
                        "• Restored the legacy blue-to-yellow color ramp for static 3D plots (`3d_base`) to maintain consistency with published papers.<br>",
                        "• Added FAQ section with comprehensive data formatting guide for flawless checkerboard matrix imports.<br>",
                        "• Implemented a real-time computation progress bar during reactive synergy evaluations.<br>",
                        "• Created a standardized Docker environment for seamless distribution and local execution.")),
                 br(),
                 h5("May 30, 2026"),
                 p(HTML("<b>v1.0 Complete Engine & Modern Visuals Redesign:</b><br>",
                        "• Full modernization of the R Shiny dashboard with a premium, sleek light theme layout.<br>",
                        "• Expanded calculation pipelines to support 4 reference synergy models: HSA, Bliss, Loewe, and ZIP.<br>",
                        "• Added 4PL Hill curve-fitting for accurate single-agent concentration-response profiling.")),
                 br(),
                 h5("April 23, 2015"),
                 p(HTML("<b>v0.1 Legacy Launch:</b><br>",
                        "• Original release with basic cell viability normalization, raw data previews, and early Bliss and HSA calculation routines."))
        ),
        
        tabPanel("FAQ",
                 h4("Frequently Asked Questions"),
                 h5("What does an outline mean in Compare models?"),
                 p("At least one of Bliss, Loewe and HSA is above the positive tolerance and one falls below its negative. Changing the tolerance affects flags and counts only. Controls are excluded from the table."),
                 h5("How do I read the 3D surfaces and single-agent curves?"),
                 p("In Compare models, select Preview 3D surfaces and single-agent effects. Switch between Front and Opposite corner. ",
                   "Score heights use percentage points. Observed and reference heights use percent inhibition. Dose steps have equal spacing. ",
                   "For free rotation, use the Plotly surface under Data visualization."),
                 p("The circles show measured inhibition when the other agent is absent. The solid curve shows the fit or interpolation. ",
                   "The dashed line marks the FICI endpoint. Expand the dose table to compare each measurement with the curve."),
                 h5("What is included when I share an offline report?"),
                 p("The HTML file contains all measurements, including replicates and applied edits, settings, calculations, figures and citations. ",
                   "Check the contents before sharing. It opens offline even if the preview was closed."),
                 h5("Can I reproduce a report?"),
                 p("Save it as report.html. In the matching CheckerBoardR source directory run ",
                   tags$code("Rscript --vanilla replay_report.R report.html results.csv figure.svg"),
                   ". Use the R version recorded in the report. Replay checks the calculation file and compares the recalculated CSV with the saved values."),
                 h5("How should I cite CheckerBoardR?"),
                 p("Please cite ", tags$a(href = "https://doi.org/10.1038/sdata.2016.95",
                   "Wildenhain et al., Scientific Data 3, 160095 (2016)"),
                   ". Use Copy citation on the About tab or below the methods paragraph. ",
                   "If you use a published checkerboard, also cite the source study linked from its catalogue entry."),
                 h5("Which earlier results should I check?"),
                 p("Rerun Loewe and Consensus from the original matrix with the same settings. Recreate figures with replicate uncertainty or an inverted axis. ",
                   "If your doses used scientific notation or you pasted a labelled grid, confirm both axes before rerunning any model. ",
                   "For older MCP plots, compare the displayed units with the source file."),
                 h5("What does Loewe_limited mean in my CSV?"),
                 p("TRUE marks a dose pair where the solver reached a plateau or response boundary without an exact solution. ",
                   "With replicates, one limited estimate is enough to set the flag. Inspect the single-agent curves before interpreting that well."),
                 h5("Why is the dashed line missing from my isobologram?"),
                 p("Each agent must reach the chosen inhibition endpoint alone. For example, a 90% contour can appear even if only the combination reaches 90%. ",
                   "In that case the plot omits the additivity line and shading, and the minimum FICI is unavailable."),
                 h5("Does inverting the plot change the score?"),
                 p("No. Inversion reverses the heatmap colours or the 3D height axis. Read the signed values and legend. ",
                   "The SEM and bootstrap interval stay with the same dose pair."),
                 h5("Why does the copied methods paragraph change?"),
                 p("The paragraph summarizes your selection under Matrix to visualize. Select Synergy score before copying if you want to report interaction scores. ",
                   "Data visualization averages the whole grid in fractional units. Compare models and the catalogue use percentage points over wells containing both drugs."),
                 h5("Why do some ChemGRID records show growth only?"),
                 p("The archive preserves the wells, but some dose labels or compound assignments are unresolved. Each record describes the evidence. You can edit growth, change views and download the grid. Interaction scores are withheld until the dose map is confirmed."),
                 h5("How do I load and edit a published matrix?"),
                 p("Choose a pair in the ", tags$a(href = "catalogue/index.html", "published catalogue"),
                   ", then select Open in CheckerBoardR. Expand Edit measurements and select Apply changes to recalculate. ",
                   "Download current CSV saves your copy. Restore published values resets it."),
                 h5("How do I paste a grid with dose labels?"),
                 p("Choose Paste Data and the matching separator. Put Drug A doses across the top and Drug B doses down the left. ",
                   "Leave the top-left cell blank or enter ", code("conc"), ". Include one zero dose on each axis. ",
                   "Labels such as ", code("1e-5uM"), " and ", code("1e3nM"), " are accepted. Check the preview and select the correct data representation."),
                 h6("Tab-separated example"),
                 pre("conc\t0uM\t.25uM\t.5uM\t1uM\t2uM\n0uM\t0.98\t0.95\t0.90\t0.85\t0.80\n.5uM\t0.92\t0.88\t0.82\t0.75\t0.70\n1uM\t0.85\t0.80\t0.72\t0.60\t0.55\n2uM\t0.75\t0.70\t0.60\t0.50\t0.42"),
                 br(),
                 h5("Which file formats can I use?"),
                 p("Upload a CSV, TSV, TAB or text matrix, or paste a comma-, tab- or semicolon-separated grid. ",
                   "For matched replicates, upload all files together with identical dose labels and dimensions."),
                 h5("How do I use JSON or XML?"),
                 p("Select Paste Data and paste the complete payload. CheckerBoardR reads the agent names, doses, measurements and settings."),
                 h6("JSON example for Paclitaxel and Carboplatin"),
                 pre("{\n  \"drug_a\": \"Paclitaxel\",\n  \"drug_b\": \"Carboplatin\",\n  \"concentrations_a\": [0.0, 0.25, 0.5, 1.0, 2.0, 4.0],\n  \"concentrations_b\": [0.0, 5.0, 10.0, 20.0, 40.0, 80.0],\n  \"data_type\": \"viability\",\n  \"matrix\": [\n    [1.00, 0.95, 0.90, 0.82, 0.70, 0.55],\n    [0.92, 0.88, 0.82, 0.73, 0.60, 0.42],\n    [0.85, 0.80, 0.72, 0.61, 0.48, 0.32],\n    [0.72, 0.65, 0.58, 0.45, 0.35, 0.20],\n    [0.55, 0.48, 0.40, 0.30, 0.22, 0.12],\n    [0.38, 0.30, 0.22, 0.15, 0.10, 0.05]\n  ],\n  \"settings\": {\n    \"synergy_model\": \"Bliss\",\n    \"plot_engine\": \"2d_ggplot\",\n    \"theme_preset\": \"Nature\",\n    \"orientation\": \"synergism\"\n  }\n}"),
                 
                 h6("XML example for Fluconazole and Voriconazole"),
                 pre("<drug_combination>\n  <drug_a name=\"Fluconazole\">\n    <concentrations>0,0.125,0.25,0.5,1.0,2.0</concentrations>\n  </drug_a>\n  <drug_b name=\"Voriconazole\">\n    <concentrations>0,0.015,0.03,0.06,0.12,0.24</concentrations>\n  </drug_b>\n  <data_representation>viability</data_representation>\n  <matrix>\n    <row>1.00,0.94,0.88,0.80,0.72,0.65</row>\n    <row>0.95,0.89,0.82,0.75,0.68,0.60</row>\n    <row>0.88,0.82,0.75,0.68,0.60,0.52</row>\n    <row>0.78,0.72,0.65,0.58,0.50,0.42</row>\n    <row>0.65,0.58,0.50,0.42,0.35,0.28</row>\n    <row>0.50,0.42,0.35,0.28,0.20,0.12</row>\n  </matrix>\n  <settings>\n    <synergy_model>Loewe</synergy_model>\n    <plot_engine>2d_ggplot</plot_engine>\n    <theme_preset>Science</theme_preset>\n    <orientation>synergism</orientation>\n  </settings>\n</drug_combination>"),
                 br(),
                 h5("What is the Model Context Protocol (MCP) server, and how do I configure it?"),
                 p("Both local MCP tools return a model comparison. Use .png for single plots, .svg or .pdf for multi-panel figures and .html for a report. Use ", code("calculate_synergy_from_csv"),
                   " for CSV, TSV or TAB files and ", code("calculate_synergy_mcp"), " for JSON or XML. ",
                   "The file importer preserves each axis unit. Use one unit per axis. ",
                   tags$a(href = "https://github.com/jwildenhain/CheckerBoardR.shiny/wiki/MCP-setup-and-LLM-workflow", "MCP setup and examples")),
                 pre("{\n  \"mcpServers\": {\n    \"checkerboardr-mcp\": {\n      \"command\": \"python3\",\n      \"args\": [\n        \"/path/to/CheckerBoardR.shiny/checkerboardr_mcp_server.py\"\n      ]\n    }\n  }\n}"),
                 br(),
                 h5("How do I build and run the Docker container locally?"),
                 p("Run these commands in the project root and open ",
                   tags$a(href = "http://localhost:3838", "localhost:3838"), " in your browser."),
                 pre("docker build -t checkerboardr .\ndocker run -d -p 3838:3838 --name checkerboardr-app checkerboardr")
        ),
        
        id = "tabs1"
      )
    )
  )
))
