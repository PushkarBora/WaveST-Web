# ============================================================
#  WaveST
#  Wavelet-Based Spatial Time Series Models (WaveSARIMA and WaveSNN)
#  ICAR-Indian Agricultural Statistics Research Institute, New Delhi
# ------------------------------------------------------------
#  Run locally :  shiny::runApp("path/to/WaveST_App")
#  Packages    :  see install_packages.R
#  Engine      :  R/wavest_engine.R  |  Data: R/data_utils.R  |  Plots: R/plots.R
# ============================================================

suppressPackageStartupMessages({
  library(shiny)
  library(bslib)
  library(DT)
  library(plotly)
  library(shinycssloaders)
})
# Files in R/ are sourced automatically by Shiny.

options(shiny.maxRequestSize = 50 * 1024^2)

APP_TITLE    <- "WaveST"
APP_TAGLINE  <- "Wavelet-Based Spatial Time Series Models"
IASRI_URL    <- "https://www.iasri.res.in/"
COUNTER_FILE <- "visitor_count.txt"
SAMPLE_XLSX  <- "sample_data/Sample_WaveST_data.xlsx"
SAMPLE_FILES <- c(data = "sample_data/Sample_WaveST_data.csv", weights = "sample_data/Sample_WaveST_spatial_matrix.csv",
                  coords = "sample_data/Sample_WaveST_coordinates.csv")
CRAN_URL     <- "https://CRAN.R-project.org/package=WaveST"

increment_counter <- function() {
  n <- suppressWarnings(tryCatch(as.numeric(readLines(COUNTER_FILE, warn = FALSE)[1]), error = function(e) 0))
  if (length(n) == 0 || is.na(n)) n <- 0
  n <- n + 1
  tryCatch(writeLines(as.character(n), COUNTER_FILE), error = function(e) NULL)
  n
}

NEEDED_PKGS  <- c("forecast", "neuralnet", "wavelets", "lubridate", "readxl", "openxlsx")
MISSING_PKGS <- NEEDED_PKGS[!vapply(NEEDED_PKGS, requireNamespace, logical(1), quietly = TRUE)]

DT_STYLE <- local({
  st <- tryCatch(eval(formals(DT::datatable)$style), error = function(e) character())
  if ("bootstrap5" %in% st) "bootstrap5" else "bootstrap4"
})

spin <- function(x) shinycssloaders::withSpinner(x, type = 6, color = "#be185d")
stat_box <- function(label, value, icon_name, cls = "") {
  div(class = paste("stat", cls), div(class = "si", icon(icon_name)), div(div(class = "sv", value), div(class = "sl", label)))
}
help_txt <- function(...) div(class = "help", ...)

dt_out <- function(df, digits = 4, page = 10, dom = "Bfrtip", int_cols = NULL) {
  if (is.null(df) || !NROW(df)) return(DT::datatable(data.frame(Message = "Nothing to show"), rownames = FALSE, style = DT_STYLE, options = list(dom = "t")))
  df <- as.data.frame(df, stringsAsFactors = FALSE)
  num <- names(df)[vapply(df, is.double, logical(1)) & !names(df) %in% int_cols]
  dt <- DT::datatable(df, rownames = FALSE, extensions = "Buttons", style = DT_STYLE, class = "table-sm table-striped table-hover nowrap",
                      options = list(dom = dom, buttons = c("copy", "csv", "excel"), pageLength = page, scrollX = TRUE,
                                     lengthMenu = c(10, 25, 50, 100)))
  if (length(num)) dt <- DT::formatRound(dt, num, digits)
  dt
}

range_vals <- function(mn, mx, st, label) {
  if (any(is.na(c(mn, mx, st)))) stop(label, ": fill in min, max and step.")
  if (st <= 0) stop(label, ": step must be positive.")
  if (mx < mn) stop(label, ": max must not be smaller than min.")
  v <- unique(round(seq(mn, mx, by = st)))
  if (any(v < 1)) stop(label, ": values must be 1 or more.")
  v
}
parse_num_list <- function(txt, label) {
  v <- suppressWarnings(as.numeric(trimws(unlist(strsplit(txt %||% "", "[,; ]+")))))
  v <- v[!is.na(v)]
  if (!length(v) || any(v <= 0)) stop(label, ": enter one or more positive numbers separated by commas.")
  unique(v)
}
parse_hidden <- function(txt) {
  parts <- trimws(unlist(strsplit(txt %||% "", ";")))
  parts <- parts[nzchar(parts)]
  out <- lapply(parts, function(p) { v <- suppressWarnings(as.integer(trimws(unlist(strsplit(p, "[-, ]+"))))); v[!is.na(v)] })
  out <- Filter(function(v) length(v) && all(v >= 1), out)
  if (!length(out)) stop("Hidden layers: enter one or more sizes, e.g. 5; 10; 10,5")
  out
}

MODELS <- list(
  WaveSARIMA = list(name = "WaveSARIMA", full = "Wavelet based Spatial ARIMA", icon = "chart-line", pkg = "forecast", cls = "",
                    blurb = paste("ARIMA selected by forecast::auto.arima() with the lagged series and the MODWT wavelet sub-series of the",
                                  "lagged and spatially weighted series as regressors. Fast; one model per location.")),
  WaveSNN = list(name = "WaveSNN", full = "Wavelet based Spatial Neural Network", icon = "circle-nodes", pkg = "neuralnet", cls = "g",
                 blurb = paste("Feed-forward neural network (neuralnet) on the same wavelet and spatial features, with a search over hidden",
                               "layers, threshold, stepmax and algorithm. Captures non-linear patterns; slower.")))

# ============================================================
#  UI
# ============================================================

banner <- div(class = "top-banner",
              tags$a(href = IASRI_URL, target = "_blank", title = "Visit ICAR-IASRI website",
                     tags$img(src = "img/iasri_logo.png", alt = "ICAR-Indian Agricultural Statistics Research Institute")))

footer <- tags$footer(
  class = "site-footer",
  div(class = "fi",
      div(div(class = "copy", HTML("&copy; 2026 "),
              tags$a(href = IASRI_URL, target = "_blank", "ICAR-Indian Agricultural Statistics Research Institute"),
              ", New Delhi. All rights reserved."),
          div(class = "addr", "Library Avenue, PUSA, New Delhi - 110012, India")),
      div(class = "visitor", icon("users"),
          div(div(class = "vl", "Visitors"), div(class = "vn", textOutput("visitor_count", inline = TRUE))))))

# ---------------- HOME ----------------
home_tab <- tabPanel(
  "Home", value = "home", icon = icon("house"),
  div(class = "hero",
      div(class = "hero-inner",
          div(span(class = "pill", icon("water"), " ICAR-IASRI | Statistical Web Tool"),
              h1(APP_TITLE, tags$br(), span(class = "accent", style = "font-size:1.6rem;", APP_TAGLINE)),
              p(class = "lead",
                "Forecast time series observed at several locations (markets, districts, stations) by combining ",
                tags$b("multi-resolution wavelet information"), " with ", tags$b("spatial dependence"), " between the locations. ",
                "Two models are available: ", tags$b("WaveSARIMA"), " (wavelet based spatial ARIMA) and ", tags$b("WaveSNN"),
                " (wavelet based spatial neural network), as implemented in the R package ",
                tags$a(href = CRAN_URL, target = "_blank", style = "color:#fbbf24;", "WaveST"), "."),
              div(class = "hero-actions",
                  actionButton("go_model", label = tagList(icon("play"), " Start Modelling"), class = "btn-gold"),
                  actionButton("go_instr", label = tagList(icon("book-open"), " How to use"), class = "btn-ghost"))),
          div(class = "hero-card",
              h5(icon("diagram-project"), " How WaveST works"),
              div(class = "mini-step", div(class = "num", "1"), div("Upload the series of all locations (one column per location) and a spatial weight matrix W")),
              div(class = "mini-step", div(class = "num", "2"), div("Spatial transform B = Data \u00d7 W gives the neighbourhood-weighted series")),
              div(class = "mini-step", div(class = "num", "3"), div("Lags of the data and of B are decomposed by the MODWT into wavelet sub-series")),
              div(class = "mini-step", div(class = "num", "4"), div("WaveSARIMA and / or WaveSNN are fitted on a time-ordered training set")),
              div(class = "mini-step", div(class = "num", "5"), div("Accuracy (RMSE, MAE, R\u00b2, MAPE) on training and test sets, plots and downloads"))))),
  div(class = "page-wrap",
      div(class = "eyebrow", "About the method"),
      h2(class = "section-title", "Why wavelets and spatial information?"),
      p(class = "section-sub",
        "Agricultural prices, yields and weather series are noisy and non-stationary, and neighbouring locations move together. ",
        "Wavelets split each series into smooth and detailed components at several time scales, while the spatial weight matrix brings ",
        "in information from the neighbours. Using both improves forecasts under noise and non-stationarity."),
      div(class = "feature-grid",
          div(class = "feature", div(class = "ico", icon("map-location-dot")), h4("Spatial weights"),
              p("Upload your own k \u00d7 k matrix, build one from coordinates (inverse distance, k nearest neighbours, distance band) ",
                "or use equal weights. Rows can be standardised to sum to one.")),
          div(class = "feature g", div(class = "ico", icon("wave-square")), h4("MODWT wavelet features"),
              p("Maximal overlap discrete wavelet transform of every lagged series with the filter (Haar, Daubechies d4-d20, ",
                "least asymmetric la8-la20, ...) and level of your choice.")),
          div(class = "feature o", div(class = "ico", icon("chart-line")), h4("WaveSARIMA"),
              p("auto.arima() with wavelet regressors; constant and collinear regressors are removed automatically. ",
                "Seasonal ARIMA is available by setting the seasonal period.")),
          div(class = "feature", div(class = "ico", icon("circle-nodes")), h4("WaveSNN"),
              p("neuralnet models with a grid of hidden layers, thresholds, step limits and algorithms; the best network ",
                "for every location is kept.")),
          div(class = "feature g", div(class = "ico", icon("sliders")), h4("Tuning"),
              p("Each of Lag and wavelet level can be a single value or a range, and several wavelet filters can be compared; ",
                "the best setting is chosen for each location and model.")),
          div(class = "feature o", div(class = "ico", icon("file-excel")), h4("Results and downloads"),
              p("Accuracy tables, selected ARIMA orders and network settings, actual vs predicted plots, residuals, wavelet ",
                "decompositions and a complete Excel workbook."))),
      br(),
      div(class = "panel",
          withMathJax(),
          h3(icon("square-root-variable"), " Model in brief"),
          p(tags$b("1. Spatial transform."), " With \\(Y\\) the \\(T \\times k\\) data matrix (time \\(\\times\\) locations) and \\(W\\) the \\(k \\times k\\) spatial matrix:"),
          div(class = "equation", "$$B = Y\\,W, \\qquad B_{t,j} = \\sum_{i=1}^{k} Y_{t,i}\\,w_{ij}$$"),
          p(tags$b("2. Lags."), " For every location \\(j\\) and \\(\\ell = 1, \\dots, L\\): \\(Y_{t-\\ell,j}\\) and \\(B_{t-\\ell,j}\\)."),
          p(tags$b("3. Wavelet sub-series."), " Each lagged column \\(x_t\\) is decomposed by the MODWT up to level \\(J\\):"),
          div(class = "equation", "$$x_t \\;\\rightarrow\\; \\{ W_{1,t}, W_{2,t}, \\dots, W_{J,t},\\; V_{J,t} \\}$$"),
          p("The detail coefficients \\(W_{j}\\) capture changes at scale \\(2^{j-1}\\), and the smooth \\(V_J\\) captures the long-run level."),
          p(tags$b("4. Models."), " For each target location the features are the lagged data and all wavelet sub-series \\(\\mathbf{z}_t\\):"),
          div(class = "equation", "$$\\textbf{WaveSARIMA:}\\; \\phi(B)\\,(1-B)^d\\,(y_t - \\boldsymbol\\beta'\\mathbf z_t) = \\theta(B)\\,\\varepsilon_t \\qquad
                                     \\textbf{WaveSNN:}\\; \\hat y_t = f_{\\text{NN}}(\\mathbf z_t)$$"),
          p(tags$b("5. Accuracy."), " With \\(e_t = y_t - \\hat y_t\\) on the training and the test set:"),
          div(class = "equation", "$$RMSE = \\sqrt{\\tfrac1n\\sum e_t^2},\\quad MAE = \\tfrac1n\\sum |e_t|,\\quad R^2 = 1 - \\frac{\\sum e_t^2}{\\sum (y_t-\\bar y)^2},\\quad MAPE = \\tfrac{100}{n}\\sum \\left|\\frac{e_t}{y_t}\\right|$$"),
          p(class = "muted", "Reference: Paul, R.K., Yeasin, M. and Manjunatha, B. (2025). WaveDeepCrop: wavelet enhanced deep learning framework for noise-resilient crop yield forecasting. ",
            tags$i("Proceedings of the Indian National Science Academy"), ", 91(4), 1310-1323.")),
      div(class = "eyebrow", style = "margin-top:26px;", "Workflow"),
      div(class = "flow", style = "margin-top:10px;",
          div(class = "st", icon("file-arrow-up"), tags$b("Upload"), span("Series of all locations")),
          div(class = "st", icon("map-location-dot"), tags$b("Spatial matrix"), span("Upload, coordinates or equal")),
          div(class = "st", icon("chart-simple"), tags$b("Explore"), span("Statistics and correlations")),
          div(class = "st", icon("sliders"), tags$b("Configure"), span("Split, models, hyperparameters")),
          div(class = "st", icon("square-poll-vertical"), tags$b("Results"), span("Accuracy, plots, downloads")))))

# ---------------- MODEL ----------------
upload_panel <- tagList(
  fluidRow(
    column(5, card(class = "card-y",
                   card_header(icon("circle-info"), "What should the file contain?", span(class = "sub", "One column per location")),
                   card_body(
                     tags$ul(style = "padding-left:18px;margin-bottom:8px;",
                             tags$li(tags$b("Time column (optional):"), " any format - years, months (2015-01, Jan-2015), dates, weeks, quarters; read automatically."),
                             tags$li(tags$b("One numeric column per location"), " (market, district, station ...), all over the same time points."),
                             tags$li("At least about 40 time points are recommended (lags and the test set use some of them)."),
                             tags$li(tags$b("Spatial matrix"), " (next step): k \u00d7 k, in the same order as the location columns, or with the location names.")),
                     tags$table(class = "mini-table",
                                tags$tr(tags$th("Month"), tags$th("Market_1"), tags$th("Market_2"), tags$th("Market_3"), tags$th("...")),
                                tags$tr(tags$td("2010-01"), tags$td("2150.0"), tags$td("2240.0"), tags$td("2300.0"), tags$td("...")),
                                tags$tr(tags$td("2010-02"), tags$td("2177.4"), tags$td("2179.4"), tags$td("2306.5"), tags$td("...")),
                                tags$tr(tags$td("..."), tags$td("..."), tags$td("..."), tags$td("..."), tags$td("..."))),
                     div(class = "sample-row", icon("file-arrow-down"), "Sample files:",
                         downloadButton("dl_sample_xlsx", "Excel (3 sheets)", class = "btn-soft"),
                         downloadButton("dl_sample_csv", "Data CSV", class = "btn-soft"),
                         downloadButton("dl_sample_w", "Matrix CSV", class = "btn-soft"),
                         downloadButton("dl_sample_coord", "Coordinates CSV", class = "btn-soft")),
                     help_txt("Sample: simulated monthly prices (Rs/quintal) of a commodity in five neighbouring markets, Jan 2010 - Dec 2024, with a spatial weight matrix and coordinates."),
                     div(style = "margin-top:10px;", actionButton("load_sample", tagList(icon("database"), " Load sample data"), class = "btn-soft"))))),
    column(7, card(class = "card-x",
                   card_header(icon("upload"), "Upload your data", span(class = "sub", "CSV, XLSX or XLS")),
                   card_body(
                     div(class = "upload-zone",
                         fileInput("file", NULL, accept = c(".csv", ".xlsx", ".xls", ".txt", ".tsv"),
                                   buttonLabel = tagList(icon("upload"), " Browse"), placeholder = "Data file", width = "100%")),
                     uiOutput("file_info"),
                     uiOutput("sheet_ui"),
                     fluidRow(column(6, selectInput("time_col", "Time column", choices = NULL, width = "100%")),
                              column(6, selectInput("time_fmt", "Time format", time_format_choices, "auto", width = "100%"))),
                     selectizeInput("locs", "Location columns (series)", choices = NULL, multiple = TRUE, width = "100%",
                                    options = list(plugins = list("remove_button"))),
                     help_txt("The order of these columns must match the rows / columns of the spatial matrix (or the matrix must carry the same names)."),
                     selectInput("missing", "Missing values", c("Fill by linear interpolation" = "interpolate", "Remove rows with a missing value" = "drop"),
                                 "interpolate", width = "100%"))))),
  uiOutput("data_status"),
  conditionalPanel("output.has_data",
                   uiOutput("data_stats"),
                   card(card_header(icon("table"), "Data preview"), card_body(DTOutput("tbl_preview"))),
                   div(style = "text-align:right;", actionButton("to_w", tagList("Next: Spatial matrix ", icon("arrow-right")), class = "btn-primary-x"))))

weights_panel <- tagList(
  conditionalPanel("!output.has_data", div(class = "note warn", icon("hourglass-half"), " Upload data (or load the sample) first.")),
  fluidRow(
    column(5, card(class = "card-y",
                   card_header(icon("map-location-dot"), "Spatial weight matrix W", span(class = "sub", "k \u00d7 k, k = number of locations")),
                   card_body(
                     div(class = "w-src", radioButtons("w_src", "Source", c("Upload a matrix" = "upload", "Build from coordinates" = "coords",
                                                                             "Equal weights (all other locations)" = "equal"), "upload")),
                     conditionalPanel("input.w_src == 'upload'",
                                      fileInput("w_file", "Matrix file", accept = c(".csv", ".xlsx", ".xls", ".txt"), width = "100%",
                                                buttonLabel = tagList(icon("upload"), " Browse"), placeholder = "CSV or Excel"),
                                      uiOutput("w_sheet_ui"),
                                      help_txt("Square numeric matrix. Location names in the first column and header row are optional; with names, rows and columns are matched to the location columns.")),
                     conditionalPanel("input.w_src == 'coords'",
                                      fileInput("c_file", "Coordinates file", accept = c(".csv", ".xlsx", ".xls", ".txt"), width = "100%",
                                                buttonLabel = tagList(icon("upload"), " Browse"), placeholder = "Location, Latitude, Longitude"),
                                      uiOutput("c_sheet_ui"),
                                      selectInput("w_type", "Weights", c("Inverse distance (1 / d^p)" = "idw", "k nearest neighbours" = "knn",
                                                                         "Distance band (neighbours within d km)" = "band"), "idw", width = "100%"),
                                      conditionalPanel("input.w_type == 'idw'", numericInput("w_power", "Power p", 1, min = 0.1, step = 0.5, width = "100%")),
                                      conditionalPanel("input.w_type == 'knn'", numericInput("w_knn", "Number of neighbours k", 2, min = 1, step = 1, width = "100%")),
                                      conditionalPanel("input.w_type != 'knn'", numericInput("w_cut", "Distance limit (km, or map units; blank = none for inverse distance)", NA, min = 0, width = "100%")),
                                      help_txt("Columns: location name (as in the data), latitude and longitude (great-circle distance in km) or Y and X (straight-line distance).")),
                     checkboxInput("w_rowstd", "Row-standardise (each row sums to 1)", TRUE),
                     help_txt("Row standardisation makes B the weighted average of the neighbours. Coordinate-based and equal weights are always row-standardised.")))),
    column(7, card(class = "card-x",
                   card_header(icon("circle-nodes"), "Spatial network", span(class = "sub", "Line width = weight")),
                   card_body(uiOutput("w_status"), spin(plotlyOutput("pl_w_net", height = "380px")))))),
  conditionalPanel("output.has_w",
                   fluidRow(
                     column(7, card(card_header(icon("table-cells"), "Weight matrix (rows: location, columns: neighbour)"),
                                    card_body(spin(plotlyOutput("pl_w_heat", height = "380px"))))),
                     column(5, card(card_header(icon("list"), "Neighbours per location"), card_body(DTOutput("tbl_w_sum"))))),
                   div(style = "text-align:right;", actionButton("to_desc", tagList("Next: Descriptive statistics ", icon("arrow-right")), class = "btn-primary-x"))))

desc_panel <- tagList(
  conditionalPanel("!output.has_data", div(class = "note warn", icon("hourglass-half"), " Upload data (or load the sample) first.")),
  conditionalPanel("output.has_data",
                   card(card_header(icon("table"), "Summary statistics by location"), card_body(DTOutput("tbl_desc"))),
                   fluidRow(
                     column(8, card(card_header(icon("chart-line"), "Series of all locations",
                                                span(class = "sub", checkboxInput("desc_scale", "Standardise (z-scores)", FALSE))),
                                    card_body(spin(plotlyOutput("pl_series", height = "400px"))))),
                     column(4, card(card_header(icon("table-cells"), "Correlation between locations"),
                                    card_body(spin(plotlyOutput("pl_corr", height = "400px")))))),
                   div(style = "text-align:right;", actionButton("to_split", tagList("Next: Train-test split ", icon("arrow-right")), class = "btn-primary-x"))))

split_panel <- tagList(
  conditionalPanel("!output.has_data", div(class = "note warn", icon("hourglass-half"), " Upload data (or load the sample) first.")),
  conditionalPanel("output.has_data",
                   fluidRow(
                     column(5, card(class = "card-y", card_header(icon("scissors"), "Time-ordered split"),
                                    card_body(
                                      sliderInput("split", "Training share (Split)", min = 0.5, max = 0.95, value = 0.8, step = 0.01, width = "100%"),
                                      help_txt("The first part of the series (after the rows used by the lags) trains the model; the rest is the test set. WaveST default: 0.8."),
                                      selectizeInput("targets", "Target locations (models are fitted for each)", choices = NULL, multiple = TRUE, width = "100%",
                                                     options = list(plugins = list("remove_button"))),
                                      help_txt("Default: all locations (y_cols = 1:k in WaveST). All locations are still used to build the spatial and wavelet features."),
                                      uiOutput("split_info")))),
                     column(7, card(card_header(icon("chart-line"), "Training and test periods"),
                                    card_body(selectInput("split_show", NULL, choices = NULL, width = "260px"),
                                              spin(plotlyOutput("pl_split", height = "330px")))))),
                   div(style = "text-align:right;", actionButton("to_models", tagList("Next: Choose model ", icon("arrow-right")), class = "btn-primary-x"))))

models_panel <- tagList(
  p(class = "section-sub", "Select one model or both. With both, the results show them side by side for every location."),
  div(id = "models_wrap", uiOutput("model_cards")),
  div(style = "text-align:right;margin-top:14px;", actionButton("to_hp", tagList("Next: Hyperparameters ", icon("arrow-right")), class = "btn-primary-x")))

hp_row <- function(id, label, help, single, rng, mode = "single") {
  div(class = "hp-row",
      div(class = "hp-name", tags$b(label), div(class = "help", style = "margin:2px 0 0;", help)),
      div(class = "hp-mode", radioButtons(paste0(id, "_mode"), NULL, c("Single value" = "single", "Range" = "range"), mode, inline = TRUE)),
      div(class = "hp-single", numericInput(paste0(id, "_val"), "Single value", single, min = 1, step = 1)),
      div(class = "hp-range",
          numericInput(paste0(id, "_min"), "Min", rng[1], min = 1, step = 1),
          numericInput(paste0(id, "_max"), "Max", rng[2], min = 1, step = 1),
          numericInput(paste0(id, "_step"), "Step", rng[3], min = 1, step = 1)))
}

hp_panel <- tagList(
  uiOutput("hp_title"),
  h4(class = "hp-group-title", icon("wave-square"), " Wavelet and lag settings (both models)"),
  div(class = "hp-table",
      hp_row("lag", "Lag (L)", "Maximum lag of the data and of the spatially weighted series. WaveST default: 4.", 4, c(2, 6, 2)),
      hp_row("lev", "Wavelet level (J)", "MODWT decomposition level (limited to log2 of the series length). WaveST default: 4.", 4, c(2, 4, 1))),
  fluidRow(
    column(4, selectizeInput("filters", "Wavelet filter(s)", WAVELET_FILTERS, "d4", multiple = TRUE, width = "100%",
                             options = list(plugins = list("remove_button")))),
    column(4, selectInput("boundary", "MODWT boundary", c("Periodic (WaveST default)" = "periodic", "Reflection" = "reflection"), "periodic", width = "100%")),
    column(4, selectInput("select_by", "Choose the best setting by", c("Test RMSE (as in WaveST)" = "Test_RMSE", "Test MAE" = "Test_MAE",
                                                                         "Test MAPE" = "Test_MAPE", "Training RMSE" = "Train_RMSE"), "Test_RMSE", width = "100%"))),
  help_txt("Several filters, a range of lags or levels: every combination is fitted and the best one per location and model is kept. Filters: haar, d4-d20 (Daubechies), la8-la20 (least asymmetric), bl, c (coiflet)."),
  conditionalPanel("input.models && input.models.indexOf('WaveSARIMA') > -1",
                   h4(class = "hp-group-title", icon("chart-line"), " WaveSARIMA"),
                   fluidRow(column(4, numericInput("freq", "Seasonal period m", 1, min = 1, step = 1, width = "100%")),
                            column(8, uiOutput("freq_help")))),
  conditionalPanel("input.models && input.models.indexOf('WaveSNN') > -1",
                   h4(class = "hp-group-title", icon("circle-nodes"), " WaveSNN (neural network grid)"),
                   fluidRow(
                     column(6, textInput("hidden", "Hidden layers (separate options with ;)", "5; 10; 15; 10,5; 15,10", width = "100%"),
                            help_txt("Each option is one network: '10' = one hidden layer of 10 neurons, '10,5' = two layers. WaveST default: 5; 10; 15; 10,5; 15,10.")),
                     column(3, textInput("thresholds", "Threshold(s)", "0.01", width = "100%"),
                            help_txt("Stopping criterion for the error derivatives. WaveST: 0.01, 0.001.")),
                     column(3, textInput("stepmax", "Stepmax", "100000", width = "100%"),
                            help_txt("Maximum training steps. WaveST: 100000, 200000."))),
                   fluidRow(
                     column(6, selectizeInput("algos", "Algorithm(s)", NN_ALGORITHMS, "rprop+", multiple = TRUE, width = "100%",
                                              options = list(plugins = list("remove_button"))),
                            help_txt("rprop+ / rprop-: resilient backpropagation with / without weight backtracking; sag, slr: globally convergent variants.")),
                     column(6, checkboxInput("nn_scale", "Scale inputs and target to 0-1 before training (recommended)", TRUE),
                            help_txt("Predictions are transformed back to the original units. Without scaling, networks on large values (e.g. prices) often fail to converge.")))),
  h4(class = "hp-group-title", icon("gear"), " General"),
  fluidRow(column(4, numericInput("seed", "Random seed", 123, step = 1, width = "100%"))),
  uiOutput("grid_info"),
  div(class = "run-bar",
      div(h4(style = "margin:0;", icon("gears"), " Ready to run"), uiOutput("run_summary")),
      div(actionButton("run", tagList(icon("play"), " Run WaveST"), class = "btn-run"))))

results_panel <- tagList(
  uiOutput("results_header"),
  conditionalPanel(
    "output.has_results",
    navset_card_tab(
      id = "res_tabs",
      nav_panel("Accuracy", icon = icon("bullseye"),
                uiOutput("acc_note"), DTOutput("tbl_acc"), br(),
                div(class = "plot-opts", selectInput("acc_metric", "Compare", c("Test RMSE" = "Test_RMSE", "Test MAE" = "Test_MAE", "Test R\u00b2" = "Test_R2",
                                                                               "Test MAPE (%)" = "Test_MAPE", "Training RMSE" = "Train_RMSE",
                                                                               "Training R\u00b2" = "Train_R2"), "Test_RMSE")),
                spin(plotlyOutput("pl_acc", height = "420px"))),
      nav_panel("Model details", icon = icon("list-check"),
                uiOutput("details_ui")),
      nav_panel("Actual vs predicted", icon = icon("chart-line"),
                div(class = "plot-opts", selectInput("fit_target", "Location", choices = NULL),
                    checkboxGroupInput("fit_models", "Models", choices = names(MODELS), selected = names(MODELS), inline = TRUE)),
                spin(plotlyOutput("pl_fit", height = "470px")),
                fluidRow(column(6, h5("Test set: actual vs predicted"), spin(plotlyOutput("pl_scatter", height = "380px"))),
                         column(6, h5("Test-set values"), DTOutput("tbl_test")))),
      nav_panel("Residuals", icon = icon("chart-area"),
                div(class = "plot-opts", selectInput("res_target", "Location", choices = NULL)),
                spin(plotlyOutput("pl_resid", height = "430px")),
                DTOutput("tbl_resid_stats")),
      nav_panel("Wavelet decomposition", icon = icon("wave-square"),
                div(class = "note", icon("circle-info"), " MODWT of a series: detail sub-series W1 (finest, 2-period changes) to WJ, and the smooth VJ. ",
                    "WaveST decomposes every lagged and spatially weighted column in this way and uses all sub-series as model inputs."),
                div(class = "plot-opts",
                    selectInput("wv_series", "Series", choices = NULL),
                    selectInput("wv_kind", "Version", c("Observed series" = "obs", "Spatially weighted (Data \u00d7 W)" = "B")),
                    selectInput("wv_filter", "Filter", WAVELET_FILTERS, "d4"),
                    numericInput("wv_level", "Level J", 4, min = 1, max = 10, step = 1)),
                spin(plotlyOutput("pl_wave", height = "640px"))),
      nav_panel("Spatial lag", icon = icon("map-location-dot"),
                div(class = "note", icon("circle-info"), " The spatially weighted series B = Data \u00d7 W combines the location's neighbours with the weights in its column of W ",
                    "(as in WaveST: B = Data %*% W). Its lags and wavelet sub-series are model inputs."),
                div(class = "plot-opts", selectInput("sl_target", "Location", choices = NULL)),
                spin(plotlyOutput("pl_slag", height = "420px"))),
      nav_panel("Tuning", icon = icon("magnifying-glass-chart"),
                div(class = "plot-opts", selectInput("tn_model", "Model", choices = names(MODELS)), selectInput("tn_target", "Location", choices = NULL)),
                spin(plotlyOutput("pl_tune", height = "380px")),
                h5("All Lag / filter / level settings"), DTOutput("tbl_tune"),
                conditionalPanel("output.has_nn", br(), h5("Neural network runs (every hidden / threshold / stepmax / algorithm option)"), DTOutput("tbl_nn"))),
      nav_panel("Error log", icon = icon("triangle-exclamation"), uiOutput("err_note"), DTOutput("tbl_err")),
      nav_panel("Download", icon = icon("download"),
                fluidRow(
                  column(6, card(card_header(icon("file-excel"), "Excel workbook"),
                                 card_body(p("Sheets: Accuracy, Model_WaveSARIMA, Model_WaveSNN, Tuning_all, NN_tuning, Predictions (train and test for every ",
                                             "location and model), Spatial_matrix, Data_used, Settings, Error_log."),
                                           downloadButton("dl_excel", "Download results (.xlsx)", class = "btn-dl")))),
                  column(6, card(card_header(icon("file-csv"), "CSV files"),
                                 card_body(p("Accuracy table and all predictions as plain CSV files."),
                                           downloadButton("dl_acc_csv", "Accuracy (.csv)", class = "btn-dl"), " ",
                                           downloadButton("dl_pred_csv", "Predictions (.csv)", class = "btn-dl"),
                                           p(class = "muted", style = "margin-top:12px;", "Plots: use the camera icon on any plot to save it as a PNG image.")))))))))

model_tab <- tabPanel(
  "Model", value = "model", icon = icon("flask"),
  div(class = "page-wrap",
      div(class = "eyebrow", "Modelling workspace"),
      h2(class = "section-title", "WaveSARIMA and WaveSNN"),
      p(class = "section-sub", "Follow the steps from left to right. Every setting has the WaveST default."),
      div(class = "method-tabs",
          tabsetPanel(id = "steps", type = "pills",
                      tabPanel("1. Upload data", value = "upload", icon = icon("upload"), upload_panel),
                      tabPanel("2. Spatial matrix", value = "weights", icon = icon("map-location-dot"), weights_panel),
                      tabPanel("3. Descriptive statistics", value = "desc", icon = icon("chart-simple"), desc_panel),
                      tabPanel("4. Train-test split", value = "split", icon = icon("scissors"), split_panel),
                      tabPanel("5. Model", value = "models", icon = icon("cubes"), models_panel),
                      tabPanel("6. Hyperparameters", value = "hp", icon = icon("sliders"), hp_panel),
                      tabPanel("7. Results", value = "results", icon = icon("square-poll-vertical"), results_panel)))))

# ---------------- INSTRUCTIONS ----------------
ins_step <- function(n, title, ...) div(class = "ins-step", div(class = "n", n), div(h4(title), ...))

instructions_tab <- tabPanel(
  "Instructions", value = "instructions", icon = icon("book-open"),
  div(class = "page-wrap",
      div(class = "eyebrow", "User guide"),
      h2(class = "section-title", "How to use WaveST"),
      p(class = "section-sub", "Prepare two small files - the series and the spatial matrix - and follow the seven steps of the Model tab."),
      ins_step("1", "Prepare the data file",
               tags$ul(
                 tags$li("First row: column names. One row per time point, in time order."),
                 tags$li(tags$b("Time column"), " (optional): years, months, dates, weeks or quarters in any common format, e.g. 2015, 2015-01, Jan-2015, 31/01/2015, 2015Q1."),
                 tags$li(tags$b("One numeric column per location"), ", e.g. Market_1 ... Market_5. All locations must cover the same time points."),
                 tags$li("Missing values can be filled by interpolation or the rows removed (step 1).")),
               tags$table(class = "mini-table",
                          tags$tr(tags$th("Month"), tags$th("Market_1"), tags$th("Market_2"), tags$th("Market_3"), tags$th("Market_4"), tags$th("Market_5")),
                          tags$tr(tags$td("2010-01"), tags$td("2150.0"), tags$td("2240.0"), tags$td("2300.0"), tags$td("2380.0"), tags$td("2460.0")),
                          tags$tr(tags$td("2010-02"), tags$td("2177.4"), tags$td("2179.4"), tags$td("2306.5"), tags$td("2374.1"), tags$td("2422.1")),
                          tags$tr(tags$td("..."), tags$td("..."), tags$td("..."), tags$td("..."), tags$td("..."), tags$td("...")))),
      ins_step("2", "Prepare the spatial weight matrix",
               tags$ul(
                 tags$li("A square k \u00d7 k matrix, k = number of locations; entry w", tags$sub("ij"), " is the weight between location i and location j (0 on the diagonal, 0 for non-neighbours)."),
                 tags$li("Either in the same order as the location columns, or with the location names in the first column and in the header row."),
                 tags$li("No matrix? Upload coordinates (Location, Latitude, Longitude) and build inverse-distance, k-nearest-neighbour or distance-band weights, or use equal weights."),
                 tags$li("If the matrix is larger than the number of locations, its first k rows and columns are used (as in WaveST).")),
               tags$table(class = "mini-table",
                          tags$tr(tags$th("Location"), tags$th("Market_1"), tags$th("Market_2"), tags$th("Market_3"), tags$th("...")),
                          tags$tr(tags$td("Market_1"), tags$td("0"), tags$td("0.5"), tags$td("0.5"), tags$td("...")),
                          tags$tr(tags$td("Market_2"), tags$td("0.5"), tags$td("0"), tags$td("0.5"), tags$td("...")),
                          tags$tr(tags$td("..."), tags$td("..."), tags$td("..."), tags$td("..."), tags$td("...")))),
      ins_step("3", "Explore and split",
               tags$ul(
                 tags$li(tags$b("Descriptive statistics:"), " mean, SD, CV, skewness, kurtosis and the correlation between locations."),
                 tags$li(tags$b("Train-test split:"), " the training share (default 0.8) is applied after the first L rows are used for the lags. ",
                         "Choose the target locations (default: all)."))),
      ins_step("4", "Choose the model(s) and hyperparameters",
               tags$ul(
                 tags$li(tags$b("WaveSARIMA"), " - fast. Set the seasonal period (12 for monthly data) for seasonal ARIMA, or keep 1 as in WaveST."),
                 tags$li(tags$b("WaveSNN"), " - list the hidden-layer options (e.g. 5; 10; 10,5), thresholds, stepmax values and algorithms. Every combination is trained."),
                 tags$li(tags$b("Lag and wavelet level"), " can be a single value or a range (min, max, step); several wavelet filters can be selected. ",
                         "The number of settings and model fits is shown before you run."),
                 tags$li("The best setting for each location and model is chosen by test RMSE (as in WaveST) or another criterion."))),
      ins_step("5", "Read the results",
               tags$ul(
                 tags$li(tags$b("Accuracy:"), " training and test RMSE, MAE, R\u00b2 and MAPE for each location and model, with the best model marked."),
                 tags$li(tags$b("Model details:"), " ARIMA orders, number of regressors and AICc; network structure, algorithm and steps."),
                 tags$li(tags$b("Actual vs predicted, Residuals:"), " fitted values on the training period and predictions on the test period (95% interval for WaveSARIMA)."),
                 tags$li(tags$b("Wavelet decomposition, Spatial lag:"), " how the inputs of the models look."),
                 tags$li(tags$b("Tuning:"), " every setting tried, and every network run."),
                 tags$li(tags$b("Download:"), " one Excel workbook with everything, or CSV files."))),
      div(class = "panel",
          h3(icon("circle-question"), " Tips"),
          tags$ul(
            tags$li("Features grow quickly: k locations \u00d7 2 \u00d7 L lags \u00d7 (J + 1) sub-series. Keep L and J moderate when there are many locations or few time points."),
            tags$li("WaveSNN with a large grid can take several minutes. Start with one or two hidden-layer options and widen the search later."),
            tags$li("If a network does not converge, increase stepmax, use a larger threshold (0.05) or keep scaling switched on."),
            tags$li("R package: ", tags$a(href = CRAN_URL, target = "_blank", "WaveST on CRAN"), ". In WaveST 0.1.0, WaveSNN() stops with 'number of rows of matrices must match'; this web tool aligns the lagged data with the wavelet features, as WaveSARIMA() does."))))
)

# ---------------- DEVELOPERS ----------------
dev_card <- function(img, name, role, email = NULL, scholar = NULL, linkedin = NULL,
                     org = "ICAR-Indian Agricultural Statistics Research Institute, New Delhi") {
  div(class = "dev", div(class = "band"),
      tags$img(src = img, alt = name),
      div(class = "body", h4(name), div(class = "role", role), div(class = "org", org),
          div(class = "links",
              if (!is.null(email)) tags$a(class = "mail", href = paste0("mailto:", email), icon("envelope"), email),
              if (!is.null(scholar)) tags$a(class = "gs", href = scholar, target = "_blank", icon("graduation-cap"), "Google Scholar profile"),
              if (!is.null(linkedin)) tags$a(class = "li", href = linkedin, target = "_blank", icon("linkedin"), "LinkedIn profile"))))
}

developers_tab <- tabPanel(
  "Developers", value = "developers", icon = icon("users"),
  div(class = "page-wrap",
      div(class = "eyebrow", "Developer team"),
      h2(class = "section-title", "Meet the team"),
      p(class = "section-sub", "This web application was developed at ICAR-Indian Agricultural Statistics Research Institute, New Delhi."),
      div(class = "dev-grid four",
          dev_card("img/md_yeasin.jpg", "Dr. Md Yeasin", "Scientist", "yeasin.iasri@gmail.com",
                   "https://scholar.google.com/citations?user=xejMKD0AAAAJ&hl=en"),
          dev_card("img/ranjit_kumar_paul.jpg", "Dr. Ranjit Kumar Paul", "ICAR National Fellow", "ranjitstat@gmail.com",
                   "https://scholar.google.com/citations?user=wBWuZJgAAAAJ&hl=en"),
          dev_card("img/pushkar_bora.jpg", "Pushkar Bora", "Junior Research Fellow", "borapushkar1999@gmail.com",
                   "https://scholar.google.com/citations?user=xVIXGlwAAAAJ&hl=en"),
          dev_card("img/akarsh_kumar_singh.jpg", "Akarsh Kumar Singh", "PhD Student",
                   linkedin = "https://www.linkedin.com/in/akarsh-singh-a0814a327/"))))

# live progress panel (filled by www/wst_progress.js while the models run)
progress_panel <- div(id = "wst-progress", class = "wp-overlay",
  div(class = "wp-card",
      div(class = "wp-head", span(class = "wp-spin"), h4(id = "wp-title", "Running WaveST"), span(id = "wp-pct", class = "wp-pct", "0%")),
      div(class = "wp-bar", div(id = "wp-fill")),
      div(class = "wp-now", span(class = "wp-curtime", "this fit: ", span(id = "wp-cur-time", "00:00")),
          tags$b(id = "wp-now-main", "Starting ..."), div(id = "wp-now-sub"), div(id = "wp-net")),
      div(class = "wp-stats",
          div(div(class = "v", id = "wp-elapsed", "00:00"), div(class = "l", "Elapsed")),
          div(div(class = "v", id = "wp-eta", "-"), div(class = "l", "Remaining (estimate)")),
          div(div(class = "v", id = "wp-done", "0"), div(class = "l", "Fits done")),
          div(div(class = "v", id = "wp-fail", "0"), div(class = "l", "Failed"))),
      div(class = "wp-logt", "Live log (newest first)"),
      div(id = "wp-log", class = "wp-log"),
      div(class = "wp-foot",
          span("The clocks keep running while R works. One WaveSARIMA fit with many wavelet regressors can take 10-60 s; WaveSNN networks are reported one by one."),
          tags$button(id = "wp-close", type = "button", style = "display:none;", "Close"))))

ui <- tagList(
  tags$head(
    tags$link(rel = "preconnect", href = "https://fonts.googleapis.com"),
    tags$link(rel = "stylesheet", href = "https://fonts.googleapis.com/css2?family=Inter:wght@400;500;600;700;800&family=Merriweather:wght@700;900&display=swap"),
    tags$link(rel = "stylesheet", href = "styles.css"),
    tags$meta(name = "viewport", content = "width=device-width, initial-scale=1"),
    tags$meta(name = "description", content = paste(APP_TITLE, "-", APP_TAGLINE, "| ICAR-IASRI")),
    tags$link(rel = "icon", type = "image/png", href = "img/iasri_logo.png"),
    tags$script(src = "wst_progress.js")),
  banner,
  progress_panel,
  navbarPage(
    title = span(span(class = "brand-badge", "W-ST"), APP_TITLE),
    windowTitle = paste(APP_TITLE, "| ICAR-IASRI"), id = "nav", collapsible = TRUE,
    theme = bs_theme(version = 5, primary = "#be185d", secondary = "#6f5b66", success = "#0369a1", warning = "#f59e0b",
                     base_font = "Inter, Segoe UI, sans-serif", heading_font = "Merriweather, Georgia, serif", "border-radius" = "0.6rem"),
    home_tab, model_tab, instructions_tab, developers_tab),
  footer)

# ============================================================
#  SERVER
# ============================================================

server <- function(input, output, session) {

  visits <- increment_counter()
  output$visitor_count <- renderText(formatC(visits, width = 6, flag = "0", format = "d"))

  observeEvent(input$go_model, updateNavbarPage(session, "nav", "model"))
  observeEvent(input$go_instr, updateNavbarPage(session, "nav", "instructions"))
  go_step <- function(s) updateTabsetPanel(session, "steps", s)
  observeEvent(input$to_w, go_step("weights")); observeEvent(input$to_desc, go_step("desc"))
  observeEvent(input$to_split, go_step("split")); observeEvent(input$to_models, go_step("models"))
  observeEvent(input$to_hp, go_step("hp"))

  rv <- reactiveValues(path = NULL, name = NULL, sample = FALSE, w_path = NULL, w_name = NULL, c_path = NULL, c_name = NULL, res = NULL)

  # ---------------- sample files ----------------
  output$dl_sample_xlsx  <- downloadHandler(filename = function() basename(SAMPLE_XLSX), content = function(f) file.copy(SAMPLE_XLSX, f))
  output$dl_sample_csv   <- downloadHandler(filename = function() basename(SAMPLE_FILES[["data"]]), content = function(f) file.copy(SAMPLE_FILES[["data"]], f))
  output$dl_sample_w     <- downloadHandler(filename = function() basename(SAMPLE_FILES[["weights"]]), content = function(f) file.copy(SAMPLE_FILES[["weights"]], f))
  output$dl_sample_coord <- downloadHandler(filename = function() basename(SAMPLE_FILES[["coords"]]), content = function(f) file.copy(SAMPLE_FILES[["coords"]], f))

  observeEvent(input$load_sample, {
    rv$path <- SAMPLE_FILES[["data"]]; rv$name <- basename(SAMPLE_FILES[["data"]]); rv$sample <- TRUE
    rv$w_path <- SAMPLE_FILES[["weights"]]; rv$w_name <- basename(SAMPLE_FILES[["weights"]])
    rv$c_path <- SAMPLE_FILES[["coords"]]; rv$c_name <- basename(SAMPLE_FILES[["coords"]])
    updateRadioButtons(session, "w_src", selected = "upload")
    showNotification("Sample loaded: simulated monthly prices in five markets, with the spatial matrix and coordinates.", type = "message", duration = 6)
  })
  observeEvent(input$file, { rv$path <- input$file$datapath; rv$name <- input$file$name; rv$sample <- FALSE })
  observeEvent(input$w_file, { rv$w_path <- input$w_file$datapath; rv$w_name <- input$w_file$name })
  observeEvent(input$c_file, { rv$c_path <- input$c_file$datapath; rv$c_name <- input$c_file$name })

  # ---------------- data ----------------
  output$sheet_ui <- renderUI({
    req(rv$path); sh <- file_sheets(rv$path, rv$name)
    if (length(sh) > 1) selectInput("sheet", "Sheet", sh, sh[1], width = "100%")
  })
  raw <- reactive({
    req(rv$path)
    tryCatch(read_any(rv$path, rv$name, input$sheet), error = function(e) { showNotification(conditionMessage(e), type = "error"); NULL })
  })
  observeEvent(raw(), {
    df <- raw(); req(df)
    tc <- guess_date_col(df)
    first_num <- all(!is.na(to_numeric(df[[tc]])))
    if (first_num && !grepl("date|time|month|year|period|week|day|quarter", tc, ignore.case = TRUE)) tc <- NO_TIME
    updateSelectInput(session, "time_col", choices = c(NO_TIME, names(df)), selected = tc)
  })
  observeEvent(list(raw(), input$time_col), {
    df <- raw(); req(df)
    cand <- setdiff(names(df), input$time_col)
    cand <- cand[vapply(cand, function(v) sum(!is.na(to_numeric(df[[v]]))) >= 10, logical(1))]
    updateSelectizeInput(session, "locs", choices = cand, selected = cand)
  })

  prep <- reactive({
    df <- raw(); req(df, input$time_col)
    locs <- input$locs; req(length(locs) >= 1)
    keep <- c(if (input$time_col %in% names(df)) input$time_col, locs)
    p <- tryCatch(prepare_series(df[, keep, drop = FALSE], input$time_col, input$time_fmt, input$missing), error = function(e) list(error = conditionMessage(e)))
    if (!is.null(p[["error"]])) return(p)
    if (input$missing == "drop") {
      ok <- stats::complete.cases(p$data[, p$series, drop = FALSE])
      if (any(!ok)) { p$messages <- c(p$messages, sprintf("%d row(s) with a missing value were removed.", sum(!ok))); p$data <- p$data[ok, , drop = FALSE] }
    }
    if (anyNA(p$data[, p$series])) return(list(error = "Some series still have missing values (fewer than 2 observed values to interpolate)."))
    p$locs <- p$series
    p
  })
  data_ok <- reactive({ p <- prep(); is.null(p[["error"]]) && length(p$locs) >= 1 && nrow(p$data) >= 15 })
  output$has_data <- reactive(isTRUE(tryCatch(data_ok(), error = function(e) FALSE)))
  outputOptions(output, "has_data", suspendWhenHidden = FALSE)

  output$file_info <- renderUI({
    req(rv$name)
    div(class = "note ok", icon("file-circle-check"), " ", tags$b(rv$name), if (isTRUE(rv$sample)) " (sample data)")
  })
  output$data_status <- renderUI({
    if (length(MISSING_PKGS)) return(div(class = "note err", icon("triangle-exclamation"), " Package(s) not installed: ", tags$b(paste(MISSING_PKGS, collapse = ", ")),
                                         ". Close the app, run ", tags$code('source("install_packages.R")'), " and start it again."))
    if (is.null(rv$path)) return(div(class = "note warn", icon("hourglass-half"), " Upload a file or click ", tags$b("Load sample data"), " to begin."))
    p <- tryCatch(prep(), error = function(e) NULL)
    if (is.null(p)) return(NULL)
    if (!is.null(p[["error"]])) return(div(class = "note err", icon("triangle-exclamation"), " ", p[["error"]]))
    if (nrow(p$data) < 15) return(div(class = "note err", icon("triangle-exclamation"), " Only ", nrow(p$data), " time points; at least 15 (better 40+) are needed."))
    if (length(p$messages)) div(class = "note warn", icon("circle-info"), " ", HTML(paste(htmltools::htmlEscape(p$messages), collapse = "<br>")))
  })
  output$data_stats <- renderUI({
    req(data_ok()); p <- prep(); d <- p$data
    div(class = "stat-grid",
        stat_box("Time points", nrow(d), "clock"),
        stat_box("Locations", length(p$locs), "location-dot", "g"),
        stat_box("Period", paste(d$.label[1], "to", d$.label[nrow(d)]), "calendar", "o"),
        stat_box("Time unit", p$unit, "ruler-horizontal"))
  })
  output$tbl_preview <- renderDT({
    req(data_ok()); p <- prep(); d <- p$data[, c(".label", p$locs)]; names(d)[1] <- p$time_name
    dt_out(d, 3, 8)
  })

  # ---------------- spatial matrix ----------------
  output$w_sheet_ui <- renderUI({ req(rv$w_path); sh <- file_sheets(rv$w_path, rv$w_name)
    if (length(sh) > 1) selectInput("w_sheet", "Sheet", sh, if ("Spatial_Matrix" %in% sh) "Spatial_Matrix" else sh[1], width = "100%") })
  output$c_sheet_ui <- renderUI({ req(rv$c_path); sh <- file_sheets(rv$c_path, rv$c_name)
    if (length(sh) > 1) selectInput("c_sheet", "Sheet", sh, if ("Coordinates" %in% sh) "Coordinates" else sh[1], width = "100%") })

  coords <- reactive({
    req(rv$c_path)
    tryCatch(read_coords_file(rv$c_path, rv$c_name, input$c_sheet), error = function(e) list(error = conditionMessage(e)))
  })

  W <- reactive({
    req(data_ok()); locs <- prep()$locs
    out <- tryCatch({
      if (input$w_src == "equal") {
        list(W = weights_equal(locs), msg = "equal weights to all other locations (row-standardised)")
      } else if (input$w_src == "coords") {
        if (is.null(rv$c_path)) stop("Upload a coordinates file (Location, Latitude, Longitude).")
        co <- coords(); if (!is.null(co[["error"]])) stop(co[["error"]])
        cut <- suppressWarnings(as.numeric(input$w_cut))
        if (input$w_type == "band" && (is.na(cut) || cut <= 0)) stop("Enter the distance limit for distance-band weights.")
        w <- weights_from_coords(co$coords, locs, input$w_type, input$w_power %||% 1, input$w_knn %||% 2, cut, co$geographic)
        if (any(rowSums(w$W) == 0)) stop("Some locations have no neighbour within the distance limit; increase it.")
        list(W = w$W, D = w$D, msg = paste0(c(idw = "inverse distance", knn = "k nearest neighbours", band = "distance band")[[input$w_type]],
                                           " weights from ", if (co$geographic) "latitude / longitude (km)" else "X / Y coordinates", ", row-standardised"))
      } else {
        if (is.null(rv$w_path)) stop("Upload the spatial weight matrix (CSV or Excel), or choose another source.")
        M <- read_weights_file(rv$w_path, rv$w_name, input$w_sheet)
        a <- align_weights(M, locs)
        if (isTRUE(input$w_rowstd)) a$W <- row_standardise(a$W)
        list(W = a$W, msg = paste0("uploaded matrix (", nrow(M), " \u00d7 ", ncol(M), "), ", a$msg, if (isTRUE(input$w_rowstd)) ", row-standardised" else ""))
      }
    }, error = function(e) list(error = conditionMessage(e)))
    out
  })
  w_ok <- reactive({ w <- tryCatch(W(), error = function(e) NULL); !is.null(w) && is.null(w[["error"]]) })
  output$has_w <- reactive(isTRUE(w_ok()))
  outputOptions(output, "has_w", suspendWhenHidden = FALSE)

  output$w_status <- renderUI({
    req(data_ok()); w <- W()
    if (!is.null(w[["error"]])) return(div(class = "note warn", icon("circle-info"), " ", w[["error"]]))
    div(class = "note ok", icon("circle-check"), " ", nrow(w$W), " \u00d7 ", ncol(w$W), " matrix: ", w$msg, ".")
  })
  output$pl_w_net <- renderPlotly({
    req(w_ok()); co <- tryCatch(coords(), error = function(e) NULL)
    plot_weights_network(W()$W, if (!is.null(co) && is.null(co[["error"]])) co$coords else NULL)
  })
  output$pl_w_heat <- renderPlotly({ req(w_ok()); plot_heat(W()$W, digits = 3, file = "WaveST_spatial_matrix") })
  output$tbl_w_sum <- renderDT({ req(w_ok()); dt_out(weights_summary(W()$W), 3, 15, dom = "t", int_cols = "Neighbours") })

  # ---------------- descriptive statistics ----------------
  output$tbl_desc <- renderDT({
    req(data_ok()); p <- prep()
    st <- do.call(rbind, lapply(p$locs, function(l) {
      v <- p$data[[l]]; m <- mean(v); s <- stats::sd(v)
      data.frame(Location = l, N = length(v), Mean = m, Median = stats::median(v), SD = s, Min = min(v), Max = max(v),
                 `CV (%)` = 100 * s / abs(m), Skewness = mean((v - m)^3) / mean((v - m)^2)^1.5,
                 Kurtosis = mean((v - m)^4) / mean((v - m)^2)^2, check.names = FALSE)
    }))
    dt_out(st, 3, 15, int_cols = "N")
  })
  output$pl_series <- renderPlotly({ req(data_ok()); p <- prep(); plot_all_series(p, p$locs, isTRUE(input$desc_scale)) })
  output$pl_corr <- renderPlotly({
    req(data_ok()); p <- prep(); req(length(p$locs) >= 2)
    plot_heat(stats::cor(p$data[, p$locs]), digits = 2, colorscale = list(c(0, "#0369a1"), c(0.5, "#ffffff"), c(1, "#be185d")), zmid = 0,
              file = "WaveST_correlation")
  })

  # ---------------- split ----------------
  observeEvent(prep(), {
    req(data_ok()); l <- prep()$locs
    updateSelectizeInput(session, "targets", choices = l, selected = l)
    updateSelectInput(session, "split_show", choices = l, selected = l[1])
  })
  max_lag <- reactive({
    if (identical(input$lag_mode, "range")) suppressWarnings(max(input$lag_min, input$lag_max, na.rm = TRUE)) else input$lag_val %||% 4
  })
  ntrain_rows <- reactive({
    req(data_ok()); n <- nrow(prep()$data); L <- max_lag(); if (!is.finite(L)) L <- 4
    L + floor(input$split * (n - L))
  })
  output$split_info <- renderUI({
    req(data_ok()); d <- prep()$data; n <- nrow(d); L <- max_lag(); nt <- ntrain_rows()
    tagList(div(class = "stat-grid", style = "margin-bottom:0;",
                stat_box("Training", paste0(nt - L, " obs (", d$.label[L + 1], " to ", d$.label[nt], ")"), "graduation-cap"),
                stat_box("Test", paste0(n - nt, " obs (", d$.label[nt + 1], " to ", d$.label[n], ")"), "flag-checkered", "o")),
            help_txt(paste0("With Lag = ", L, ", the first ", L, " time points only provide lagged values.")))
  })
  output$pl_split <- renderPlotly({ req(data_ok(), input$split_show %in% prep()$locs); plot_split(prep(), input$split_show, ntrain_rows()) })

  # ---------------- models ----------------
  output$model_cards <- renderUI({
    checkboxGroupInput("models", NULL, selected = isolate(input$models) %||% names(MODELS), choiceValues = names(MODELS),
                       choiceNames = lapply(names(MODELS), function(k) {
                         mm <- MODELS[[k]]; ok <- requireNamespace(mm$pkg, quietly = TRUE)
                         div(class = "model-card",
                             div(class = "mc-top", span(class = paste("mc-ico", mm$cls), icon(mm$icon)),
                                 div(div(class = "mc-name", mm$name), div(class = "mc-full", mm$full))),
                             div(class = "mc-blurb", mm$blurb),
                             div(class = "mc-foot", span(class = "mc-pkg", icon("box"), " R package: ", mm$pkg),
                                 if (!ok) span(class = "mc-missing", icon("triangle-exclamation"), " package not installed")))
                       }))
  })

  outputOptions(output, "model_cards", suspendWhenHidden = FALSE)   # 'models' exists even if step 5 is skipped

  # ---------------- hyperparameters ----------------
  output$hp_title <- renderUI({
    m <- input$models
    if (!length(m)) return(div(class = "note err", icon("circle-xmark"), " No model selected - choose WaveSARIMA and / or WaveSNN in step 5."))
    div(class = "note ok", icon("cubes"), " Selected: ", tags$b(paste(m, collapse = " and ")), ". Change in step 5.")
  })
  output$freq_help <- renderUI({
    u <- tryCatch(prep()$unit, error = function(e) NULL)
    sug <- c(months = 12, quarters = 4, weeks = 52, days = 7, `half-years` = 2)
    help_txt(style = "margin-top:30px;", "1 = non-seasonal ARIMA, as in WaveST. ",
             if (!is.null(u) && u %in% names(sug)) paste0("Your data are ", u, ": use ", sug[[u]], " for seasonal ARIMA."))
  })

  spec <- reactive({
    tryCatch({
      lags <- if (identical(input$lag_mode, "range")) range_vals(input$lag_min, input$lag_max, input$lag_step, "Lag") else range_vals(input$lag_val, input$lag_val, 1, "Lag")
      levs <- if (identical(input$lev_mode, "range")) range_vals(input$lev_min, input$lev_max, input$lev_step, "Wavelet level") else range_vals(input$lev_val, input$lev_val, 1, "Wavelet level")
      if (!length(input$filters)) stop("Select at least one wavelet filter.")
      if (!length(input$models)) stop("Select at least one model in step 5.")
      if (!length(input$targets)) stop("Select at least one target location in step 4.")
      snn <- "WaveSNN" %in% input$models
      list(models = input$models, lags = lags, filters = input$filters, levels = levs, split = input$split, targets = input$targets,
           boundary = input$boundary, seed = input$seed %||% 123, freq = max(1, round(input$freq %||% 1)), select_by = input$select_by,
           hidden_grid = if (snn) parse_hidden(input$hidden) else list(5),
           threshold_grid = if (snn) parse_num_list(input$thresholds, "Threshold") else 0.01,
           stepmax_grid = if (snn) parse_num_list(input$stepmax, "Stepmax") else 1e5,
           algorithm_grid = if (snn) { if (!length(input$algos)) stop("Select at least one algorithm."); input$algos } else "rprop+",
           scale = isTRUE(input$nn_scale))
    }, error = function(e) list(error = conditionMessage(e)))
  })
  output$grid_info <- renderUI({
    s <- spec()
    if (!is.null(s[["error"]])) return(div(class = "note err", icon("circle-xmark"), " ", s[["error"]]))
    n_set <- length(s$lags) * length(s$filters) * length(s$levels); nt <- length(s$targets)
    nn <- length(s$hidden_grid) * length(s$threshold_grid) * length(s$stepmax_grid) * length(s$algorithm_grid)
    fits <- c(if ("WaveSARIMA" %in% s$models) n_set * nt, if ("WaveSNN" %in% s$models) n_set * nt * nn)
    k <- tryCatch(length(prep()$locs), error = function(e) NA)
    nfeat <- if (is.na(k)) NA else max(s$lags) * k * (1 + 2 * (max(s$levels) + 1))
    big <- sum(fits) > 300
    div(class = paste("note", if (big) "warn" else "ok"), icon("magnifying-glass-chart"),
        tags$b(" Search: "), n_set, " Lag / filter / level setting(s) \u00d7 ", nt, " location(s)",
        if ("WaveSNN" %in% s$models) paste0(" (WaveSNN: \u00d7 ", nn, " network option(s))"), " = ", tags$b(format(sum(fits), big.mark = ",")), " model fit(s).",
        tags$ul(style = "margin:6px 0 0;",
                tags$li("Lag: ", paste(s$lags, collapse = ", "), " | Level: ", paste(s$levels, collapse = ", "), " | Filter: ", paste(s$filters, collapse = ", ")),
                if (!is.na(nfeat)) tags$li("Up to about ", nfeat, " input features per model (lags + wavelet sub-series).")),
        if (big) div(tags$b("This is a large search and may take a long time; reduce the ranges or the network options.")))
  })
  output$run_summary <- renderUI({
    if (!isTRUE(tryCatch(data_ok(), error = function(e) FALSE))) return(span(class = "muted", "Upload data first."))
    if (!isTRUE(w_ok())) return(span(class = "muted", "Set up the spatial matrix in step 2."))
    s <- spec(); if (!is.null(s[["error"]])) return(span(class = "muted", s[["error"]]))
    span(class = "muted", tags$b(paste(s$models, collapse = " + ")), " | ", length(s$targets), " location(s) | split ", s$split, " | best by ", gsub("_", " ", s$select_by))
  })

  # ---------------- run ----------------
  observeEvent(input$run, {
    if (!isTRUE(tryCatch(data_ok(), error = function(e) FALSE))) { showNotification("Upload data (or load the sample) first.", type = "error"); return() }
    if (!isTRUE(w_ok())) { showNotification(paste("Spatial matrix:", W()[["error"]] %||% "not ready"), type = "error"); go_step("weights"); return() }
    s <- spec(); if (!is.null(s[["error"]])) { showNotification(s[["error"]], type = "error"); return() }
    miss <- vapply(MODELS[s$models], function(m) !requireNamespace(m$pkg, quietly = TRUE), logical(1))
    if (any(miss)) { showNotification(paste("Install package(s):", paste(vapply(MODELS[s$models][miss], `[[`, "", "pkg"), collapse = ", ")), type = "error"); return() }
    p <- prep(); X <- as.matrix(p$data[, p$locs, drop = FALSE])
    t0 <- Sys.time()
    send <- function(ev) session$sendCustomMessage("wst_progress", ev)   # delivered at once, while R is still computing
    res <- tryCatch(run_wavest(X, W()$W, s, progress = send), error = function(e) list(error = conditionMessage(e)))
    secs <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
    ok <- is.null(res[["error"]]) && !is.null(res$accuracy)
    send(list(type = "finish", ok = ok, secs = secs,
              msg = if (!is.null(res[["error"]])) res[["error"]] else if (!ok) "No model could be fitted; see the Error log." else ""))
    if (!is.null(res[["error"]])) { showNotification(res[["error"]], type = "error", duration = 10); return() }
    res$secs <- as.numeric(difftime(Sys.time(), t0, units = "secs")); res$prep <- p; res$W_msg <- W()$msg
    rv$res <- res
    go_step("results")
    if (is.null(res$accuracy)) showNotification("No model could be fitted; see the Error log.", type = "error", duration = 10)
  })

  output$has_results <- reactive(!is.null(rv$res) && !is.null(rv$res$accuracy))
  outputOptions(output, "has_results", suspendWhenHidden = FALSE)
  output$has_nn <- reactive(!is.null(rv$res$nn_tuning))
  outputOptions(output, "has_nn", suspendWhenHidden = FALSE)

  observeEvent(rv$res, {
    r <- rv$res; req(r$accuracy); tg <- unique(r$accuracy$Target); mods <- unique(r$accuracy$Model)
    for (id in c("fit_target", "res_target", "tn_target")) updateSelectInput(session, id, choices = tg, selected = tg[1])
    updateSelectInput(session, "sl_target", choices = r$prep$locs, selected = tg[1])
    updateSelectInput(session, "wv_series", choices = r$prep$locs, selected = tg[1])
    updateCheckboxGroupInput(session, "fit_models", choices = mods, selected = mods, inline = TRUE)
    updateSelectInput(session, "tn_model", choices = mods, selected = mods[1])
    updateSelectInput(session, "wv_filter", selected = r$cfg$filters[1]); updateNumericInput(session, "wv_level", value = max(r$cfg$levels))
  })

  output$results_header <- renderUI({
    r <- rv$res
    if (is.null(r)) return(div(class = "note warn", icon("hourglass-half"), " Set the options and click ", tags$b("Run WaveST"), " in step 6."))
    if (is.null(r$accuracy)) return(div(class = "note err", icon("triangle-exclamation"), " No model could be fitted. ",
                                        if (!is.null(r$errors)) r$errors$Error[1]))
    a <- r$accuracy
    best_mod <- if (length(unique(a$Model)) > 1) {
      w <- vapply(split(a, a$Target), function(d) d$Model[which.min(d$Test_RMSE)], "")
      paste(names(table(w)), table(w), sep = ": ", collapse = " | ")
    } else a$Model[1]
    div(class = "stat-grid",
        stat_box("Locations modelled", length(unique(a$Target)), "location-dot"),
        stat_box("Models", paste(unique(a$Model), collapse = " + "), "cubes", "g"),
        stat_box("Mean test RMSE", formatC(mean(a$Test_RMSE), digits = 2, format = "f", big.mark = ","), "bullseye", "o"),
        stat_box(if (length(unique(a$Model)) > 1) "Best model (locations)" else "Model", best_mod, "trophy"),
        stat_box("Run time", paste0(round(r$secs, 1), " s"), "stopwatch", "g"))
  })

  # accuracy
  output$acc_note <- renderUI({
    r <- rv$res; req(r$accuracy)
    div(class = "note", icon("circle-info"), " Best Lag / filter / level per location and model, chosen by ", tags$b(gsub("_", " ", r$cfg$select_by)),
        ". Spatial matrix: ", r$W_msg, ". ", if (length(unique(r$accuracy$Model)) > 1) "Highlighted: lower test RMSE for the location.")
  })
  output$tbl_acc <- renderDT({
    r <- rv$res; req(r$accuracy); a <- r$accuracy
    a$Best <- ""
    if (length(unique(a$Model)) > 1) for (t in unique(a$Target)) { i <- which(a$Target == t); a$Best[i[which.min(a$Test_RMSE[i])]] <- "\u2605" }
    a <- a[order(a$Target, a$Model), c("Target", "Model", "Best", "Lag", "Filter", "Level", "Features", "Train_RMSE", "Test_RMSE", "Train_MAE", "Test_MAE",
                                       "Train_R2", "Test_R2", "Train_MAPE", "Test_MAPE")]
    names(a)[1] <- "Location"
    dt <- dt_out(a, 3, 25, int_cols = c("Lag", "Level", "Features"))
    DT::formatStyle(dt, "Best", target = "row", backgroundColor = DT::styleEqual("\u2605", "#fdf0f5"), fontWeight = DT::styleEqual("\u2605", "600"))
  })
  output$pl_acc <- renderPlotly({ r <- rv$res; req(r$accuracy); plot_metric_bars(r$accuracy, input$acc_metric) })

  # details
  output$details_ui <- renderUI({
    r <- rv$res; req(r$best)
    has_s <- any(grepl("^WaveSARIMA", names(r$best))); has_n <- any(grepl("^WaveSNN", names(r$best)))
    tagList(
      if (has_s) tagList(h5(icon("chart-line"), " WaveSARIMA: selected ARIMA models"),
                         help_txt("X_used: regressors kept after removing non-finite, constant and collinear columns. AICc of the training fit."),
                         DTOutput("tbl_sarima"), br()),
      if (has_n) tagList(h5(icon("circle-nodes"), " WaveSNN: best networks"),
                         help_txt("Hidden: neurons per hidden layer. Steps and Error: training steps and final error of the selected network (on the scaled data when scaling is on)."),
                         DTOutput("tbl_snn")))
  })
  detail_tab <- function(model) {
    r <- rv$res; b <- r$best[grepl(paste0("^", model, "\\|"), names(r$best))]
    do.call(rbind, lapply(b, function(x) cbind(x$info, Lag = x$row$Lag, Filter = x$row$Filter, Level = x$row$Level)))
  }
  output$tbl_sarima <- renderDT({ d <- detail_tab("WaveSARIMA"); req(d); names(d)[1] <- "Location"; dt_out(d, 3, 25, int_cols = c("X_used", "p", "d", "q", "P", "D", "Q", "m", "Lag", "Level")) })
  output$tbl_snn <- renderDT({ d <- detail_tab("WaveSNN"); req(d); names(d)[1] <- "Location"; dt_out(d, 4, 25, int_cols = c("Inputs", "Steps", "Lag", "Level", "Stepmax")) })

  # fits
  sel_fits <- function(target, models) {
    r <- rv$res; out <- list()
    for (m in models) { b <- r$best[[paste(m, target, sep = "|")]]; if (!is.null(b)) out[[m]] <- b }
    out
  }
  output$pl_fit <- renderPlotly({
    r <- rv$res; req(r$accuracy, input$fit_target); f <- sel_fits(input$fit_target, input$fit_models); req(length(f))
    plot_fit(r$prep, input$fit_target, f)
  })
  output$pl_scatter <- renderPlotly({
    req(rv$res$accuracy, input$fit_target); f <- sel_fits(input$fit_target, input$fit_models); req(length(f)); plot_scatter(f, input$fit_target)
  })
  output$tbl_test <- renderDT({
    r <- rv$res; req(r$accuracy, input$fit_target); f <- sel_fits(input$fit_target, input$fit_models); req(length(f))
    first <- f[[1]]; te <- first$pred$test
    out <- data.frame(Time = r$prep$data$.label[first$time_index[te$Index]], Actual = te$Actual)
    for (m in names(f)) out[[m]] <- f[[m]]$pred$test$Predicted
    dt_out(out, 2, 10)
  })
  output$pl_resid <- renderPlotly({
    req(rv$res$accuracy, input$res_target); f <- sel_fits(input$res_target, names(MODELS)); req(length(f)); plot_residuals(rv$res$prep, f, input$res_target)
  })
  output$tbl_resid_stats <- renderDT({
    req(rv$res$accuracy, input$res_target); f <- sel_fits(input$res_target, names(MODELS)); req(length(f))
    out <- do.call(rbind, lapply(names(f), function(m) do.call(rbind, lapply(c("train", "test"), function(pt) {
      e <- f[[m]]$pred[[pt]]$Actual - f[[m]]$pred[[pt]]$Predicted
      lb <- tryCatch(stats::Box.test(e, lag = min(10, length(e) - 1), type = "Ljung-Box")$p.value, error = function(x) NA)
      data.frame(Model = m, Set = c(train = "Training", test = "Test")[[pt]], N = length(e), Mean = mean(e), SD = stats::sd(e),
                 Min = min(e), Max = max(e), `Ljung-Box p (autocorrelation)` = lb, check.names = FALSE)
    }))))
    dt_out(out, 3, 10, dom = "t", int_cols = "N")
  })

  # wavelet decomposition and spatial lag
  output$pl_wave <- renderPlotly({
    r <- rv$res; req(r, input$wv_series %in% r$prep$locs)
    x <- if (input$wv_kind == "B") (as.matrix(r$prep$data[, r$prep$locs]) %*% r$W)[, match(input$wv_series, r$prep$locs)] else r$prep$data[[input$wv_series]]
    dec <- tryCatch(modwt_decompose(x, input$wv_filter, input$wv_level %||% 4, r$cfg$boundary %||% "periodic"), error = function(e) NULL)
    req(dec)
    plot_wavelet(dec, r$prep$data$.label, paste0(input$wv_series, if (input$wv_kind == "B") " (spatially weighted)" else "", " - MODWT, ", input$wv_filter, ", J = ", ncol(dec) - 3))
  })
  output$pl_slag <- renderPlotly({
    r <- rv$res; req(r, input$sl_target %in% r$prep$locs)
    B <- as.matrix(r$prep$data[, r$prep$locs]) %*% r$W
    plot_spatial_lag(r$prep, input$sl_target, B[, match(input$sl_target, r$prep$locs)])
  })

  # tuning and errors
  output$pl_tune <- renderPlotly({ r <- rv$res; req(r$tuning, input$tn_target, input$tn_model); plot_tuning(r$tuning, input$tn_target, input$tn_model, r$cfg$select_by) })
  output$tbl_tune <- renderDT({ r <- rv$res; req(r$tuning); d <- r$tuning; names(d)[names(d) == "Target"] <- "Location"
    dt_out(d, 3, 15, int_cols = c("Lag", "Level", "J_used", "Features")) })
  output$tbl_nn <- renderDT({ r <- rv$res; req(r$nn_tuning); d <- r$nn_tuning; names(d)[names(d) == "Target"] <- "Location"
    dt_out(d, 3, 15, int_cols = c("Lag", "Level", "Stepmax")) })
  output$err_note <- renderUI({
    r <- rv$res; req(r)
    if (is.null(r$errors)) div(class = "note ok", icon("circle-check"), " No errors: every model was fitted.")
    else div(class = "note warn", icon("triangle-exclamation"), " ", nrow(r$errors), " setting(s) could not be fitted (other settings were used).")
  })
  output$tbl_err <- renderDT({ r <- rv$res; req(r, r$errors); dt_out(r$errors, 3, 15, int_cols = c("Lag", "Level")) })

  # ---------------- downloads ----------------
  pred_long <- function(r) {
    do.call(rbind, lapply(r$best, function(b) do.call(rbind, lapply(c("train", "test"), function(pt) {
      d <- b$pred[[pt]]
      data.frame(Model = b$model_name, Location = b$row$Target, Set = c(train = "Training", test = "Test")[[pt]],
                 Time = r$prep$data$.label[b$time_index[d$Index]], Actual = d$Actual, Predicted = d$Predicted,
                 Residual = d$Actual - d$Predicted, stringsAsFactors = FALSE)
    }))))
  }
  settings_df <- function(r) {
    s <- r$cfg
    data.frame(Setting = c("Models", "Locations (targets)", "Lag", "Wavelet filter(s)", "Wavelet level(s)", "MODWT boundary", "Training share (Split)",
                           "Best setting chosen by", "Seasonal period (WaveSARIMA)", "Hidden layers (WaveSNN)", "Threshold(s)", "Stepmax",
                           "Algorithm(s)", "Scaling (WaveSNN)", "Seed", "Spatial matrix", "Data file", "Run time (s)", "Date"),
               Value = c(paste(s$models, collapse = ", "), paste(s$targets, collapse = ", "), paste(s$lags, collapse = ", "),
                         paste(s$filters, collapse = ", "), paste(s$levels, collapse = ", "), s$boundary, s$split, s$select_by, s$freq,
                         paste(vapply(s$hidden_grid, paste, "", collapse = ","), collapse = "; "), paste(s$threshold_grid, collapse = ", "),
                         paste(s$stepmax_grid, collapse = ", "), paste(s$algorithm_grid, collapse = ", "), s$scale, s$seed, r$W_msg,
                         rv$name %||% "", round(r$secs, 1), format(Sys.time(), "%d-%m-%Y %H:%M")), stringsAsFactors = FALSE)
  }
  output$dl_excel <- downloadHandler(
    filename = function() paste0("WaveST_results_", format(Sys.time(), "%Y%m%d_%H%M"), ".xlsx"),
    content = function(file) {
      r <- rv$res; req(r)
      wb <- openxlsx::createWorkbook()
      hs <- openxlsx::createStyle(fontColour = "#FFFFFF", fgFill = "#3b0d24", textDecoration = "bold", halign = "center", border = "TopBottomLeftRight")
      add <- function(name, df) {
        if (is.null(df) || !NROW(df)) return()
        df <- as.data.frame(df); num <- vapply(df, is.double, logical(1)); df[num] <- lapply(df[num], round, 6)
        openxlsx::addWorksheet(wb, name); openxlsx::writeData(wb, name, df, headerStyle = hs)
        openxlsx::setColWidths(wb, name, seq_len(ncol(df)), "auto"); openxlsx::freezePane(wb, name, firstActiveRow = 2)
      }
      add("Accuracy", r$accuracy)
      add("Model_WaveSARIMA", detail_tab("WaveSARIMA")); add("Model_WaveSNN", detail_tab("WaveSNN"))
      add("Tuning_all", r$tuning); add("NN_tuning", r$nn_tuning)
      add("Predictions", pred_long(r))
      add("Spatial_matrix", cbind(Location = rownames(r$W), as.data.frame(r$W, check.names = FALSE)))
      d <- r$prep$data[, c(".label", r$prep$locs)]; names(d)[1] <- r$prep$time_name; add("Data_used", d)
      add("Settings", settings_df(r)); add("Error_log", r$errors)
      openxlsx::saveWorkbook(wb, file, overwrite = TRUE)
    })
  output$dl_acc_csv <- downloadHandler(filename = function() "WaveST_accuracy.csv",
                                       content = function(file) utils::write.csv(rv$res$accuracy, file, row.names = FALSE))
  output$dl_pred_csv <- downloadHandler(filename = function() "WaveST_predictions.csv",
                                        content = function(file) utils::write.csv(pred_long(rv$res), file, row.names = FALSE))
}

shinyApp(ui, server)
