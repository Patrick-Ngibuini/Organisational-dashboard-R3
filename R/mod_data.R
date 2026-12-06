# Import / export (navbar): a dialog to save all data as JSON in the seed.json
# format, or to replace it with such a file.
# Built: export_seed() -> export; replace_database() -> import_status, and on
# success the app reloads with the new data.
#
# Import is all or nothing: replace_database() loads the file into a scratch
# database first and only swaps it in when the whole file passes the checks.

#' Import / export, UI: the navbar link that opens the dialog.
mod_data_ui <- function(id) {
  ns <- NS(id)
  actionLink(ns("open"), tagList(bsicons::bs_icon("arrow-down-up"), "Import / export"),
             class = "nav-link")
}

#' Import / export, server
#' @param db_path The app database that export reads and import replaces.
#' @param on_import Function called after a successful import, to reload the
#'   app with the new data (app.R).
mod_data_server <- function(id, db_path, on_import) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    import_error <- reactiveVal(NULL)

    observeEvent(input$open, {
      import_error(NULL)
      showModal(modalDialog(
        title = "Import or export the data",
        easyClose = TRUE, footer = modalButton("Close"),
        h6("Export"),
        p("Save everything in the app as one JSON file, in the same format as seed.json."),
        downloadButton(ns("export"), "Export data (JSON)"),
        hr(),
        h6("Import"),
        p("Replace ", strong("all"), " data in the app with a JSON file in the seed.json format. ",
          "The file is checked first: if anything in it is wrong, nothing changes."),
        fileInput(ns("file"), NULL, accept = c(".json", "application/json"),
                  buttonLabel = "Choose file…", placeholder = "No file chosen"),
        uiOutput(ns("import_status"))
      ))
    })

    output$export <- downloadHandler(
      filename = \() paste0("ree_data_", Sys.Date(), ".json"),
      content = function(file) {
        con <- db_connect(db_path)
        on.exit(DBI::dbDisconnect(con))
        export_seed(con, file)
      }
    )

    observeEvent(input$file, {
      err <- tryCatch({
        replace_database(input$file$datapath, db_path)
        NULL
      }, error = conditionMessage)
      import_error(err)
      if (is.null(err)) on_import()
    })

    output$import_status <- renderUI({
      err <- req(import_error())
      div(class = "alert alert-danger mb-0",
          strong("Not imported, nothing has changed."),
          tags$pre(class = "mb-0 mt-2 small", style = "white-space: pre-wrap;", err))
    })
  })
}
