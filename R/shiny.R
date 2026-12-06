#' Launch the CMCStatR graphical user interface
#'
#' The interface supports workbook browsing, worksheet selection, analysis
#' progress, result-table and figure previews, and download of a complete
#' export folder as a zip archive.
#' @return A Shiny application object, launched invisibly.
#' @export
cmc_app <- function() {
  if (!requireNamespace("shiny", quietly = TRUE)) {
    stop(
      "The Shiny GUI is optional and is not installed.\n",
      "You can still use cmc_analyze() from R.\n",
      "To use the GUI, install the shiny package.",
      call. = FALSE
    )
  }
  ui <- shiny::fluidPage(shiny::titlePanel("CMCStatR | Critical Micelle Concentration"), shiny::sidebarLayout(shiny::sidebarPanel(shiny::fileInput("file", "Excel input (.xls or .xlsx)", accept = c(".xls", ".xlsx")), shiny::uiOutput("sheet_ui"), shiny::numericInput("reps", "Bootstrap resamples", 1000, min = 200, step = 100), shiny::checkboxInput("outliers", "Remove robust residual outliers", FALSE), shiny::actionButton("run", "Run analysis", class = "btn-primary"), shiny::hr(), shiny::downloadButton("download", "Download complete results")), shiny::mainPanel(shiny::verbatimTextOutput("status"), shiny::tableOutput("results"), shiny::plotOutput("figure", height = "500px"), shiny::h4("Scientific interpretation"), shiny::verbatimTextOutput("interpretation"))))
  server <- function(input, output, session) {
    state <- shiny::reactiveVal(NULL); status <- shiny::reactiveVal("Select an Excel file, then choose Run analysis.")
    output$sheet_ui <- shiny::renderUI({
      shiny::req(input$file)
      sheets <- tryCatch(readxl::excel_sheets(input$file$datapath), error = function(e) character())
      if (!length(sheets)) return(shiny::helpText("Unable to list worksheets. Select a readable Excel workbook."))
      if (length(sheets) == 1L) return(shiny::helpText(paste("Worksheet:", sheets[[1L]])))
      shiny::selectInput("sheet", "Worksheet", choices = sheets)
    })
    shiny::observeEvent(input$run, { shiny::req(input$file); extension <- tolower(tools::file_ext(input$file$name)); upload <- file.path(tempdir(), paste0("cmc_upload.", extension)); file.copy(input$file$datapath, upload, overwrite = TRUE); selected_sheet <- if (is.null(input$sheet) || !nzchar(input$sheet)) NULL else input$sheet; progress <- shiny::Progress$new(session, min = 0, max = 1); on.exit(progress$close(), add = TRUE); result <- tryCatch(cmc_analyze(upload, bootstrap_reps = input$reps, remove_outliers = input$outliers, progress = function(message, fraction) progress$set(message = "CMC analysis", detail = message, value = fraction), sheet = selected_sheet), error = function(e) e); if (inherits(result, "error")) { status(conditionMessage(result)); return() }; state(result); status("Analysis complete. Review the results below or download the complete export.") })
    output$status <- shiny::renderText(status())
    output$results <- shiny::renderTable({ shiny::req(state()); state()$comparison }, digits = 5)
    output$figure <- shiny::renderPlot({ shiny::req(state()); cmc_plot_main(state()) })
    output$interpretation <- shiny::renderText({ shiny::req(state()); state()$interpretation })
    output$download <- shiny::downloadHandler(
      filename = function() paste0("CMCStatR_results_", format(Sys.Date(), "%Y%m%d"), ".zip"),
      contentType = "application/zip",
      content = function(file) {
        shiny::req(state())
        output_dir <- tempfile("CMCStatR_")
        if (!dir.create(output_dir)) {
          stop("Cannot create a temporary directory for the results download.", call. = FALSE)
        }
        on.exit(unlink(output_dir, recursive = TRUE), add = TRUE)
        cmc_export_results(state(), output_dir)
        .cmc_zip_results(output_dir, file)
      }
    )
  }
  shiny::shinyApp(ui, server)
}

.cmc_zip_results <- function(output_dir, file) {
  files <- list.files(output_dir, recursive = TRUE)
  if (!length(files)) {
    stop("Cannot create the results ZIP because no export files were generated.", call. = FALSE)
  }
  tryCatch({
    zip::zipr(file, files, root = output_dir, mode = "mirror",
              include_directories = FALSE)
    if (!identical(sort(zip::zip_list(file)$filename), sort(files))) {
      stop("the archive does not contain the expected export files")
    }
  }, error = function(error) {
    if (file.exists(file) && !dir.exists(file)) unlink(file)
    stop("Cannot create the results ZIP: ", conditionMessage(error), call. = FALSE)
  })
  invisible(file)
}
