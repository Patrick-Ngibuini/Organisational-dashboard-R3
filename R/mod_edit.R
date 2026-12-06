# Projects > Edit project: a form to add, change or delete a project with its
# funding (budget per research group) and team (responsible, researchers,
# support). Saving writes to the database through save_project() (R/db.R),
# which checks the business rules first, and reloads the app on the project.
# Built: current() -> form; save_project() / delete_project() -> message.

NEW_PROJECT <- "__new__"

#' Edit project, UI
mod_edit_ui <- function(id) {
  ns <- NS(id)
  div(style = "overflow-y: auto; overflow-x: hidden;",
      uiOutput(ns("picker")),
      uiOutput(ns("form")))
}

`%|NA|%` <- function(x, y) if (length(x) == 0 || is.na(x)) y else x

#' A date field that stays empty for a missing date
#'
#' dateInput() shows today for `value = NULL`; `NA` gives an empty field but
#' Shiny warns that it cannot format it, so that warning is silenced here.
date_field <- function(id, label, x) {
  if (length(x) == 0 || is.na(x)) suppressWarnings(dateInput(id, label, value = NA))
  else dateInput(id, label, value = x)
}

#' Edit project, server
#' @param tables Named list of all node and edge tables, from [read_all()].
#' @param db_path The app database to write to.
#' @param on_change Function called with the saved project's acronym (or
#'   `NULL` after a delete), to reload the app with the new data (app.R).
#' @param selected_node reactiveVal shared by all tabs: a project selected
#'   elsewhere opens in the form.
#' @param nav_request reactiveVal: a request with `$edit` opens that project.
mod_edit_server <- function(id, tables, db_path, on_change,
                            selected_node = reactiveVal(NULL), nav_request = reactiveVal(NULL)) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    acronyms <- sort(tables$project$acronym)
    groups <- tables$research_group$abbreviation
    programmes <- sort(unique(stats::na.omit(tables$project$funding_programme)))
    staff <- tables$employee |> dplyr::arrange(last_name, first_name)
    staff_label <- paste(staff$first_name, staff$last_name, ifelse(staff$active, "", "(inactive)"))
    save_error <- reactiveVal(NULL)

    # The project to open: set by a selection elsewhere or a request, and read
    # once when the picker is first drawn (it is hidden until the tab is opened).
    wanted <- reactiveVal(acronyms[1])
    open_project <- function(acronym) {
      if (!isTRUE(acronym %in% acronyms)) return()
      wanted(acronym)
      updateSelectInput(session, "project", selected = acronym)
    }
    observeEvent(selected_node(), {
      node <- selected_node()
      if (startsWith(node, "proj:")) open_project(sub("^proj:", "", node))
    })
    observeEvent(nav_request(), open_project(nav_request()$edit))

    output$picker <- renderUI({
      selectInput(ns("project"), "Project", width = "100%",
                  choices = c(acronyms, "+ New project" = NEW_PROJECT), selected = isolate(wanted()))
    })

    is_new <- reactive(identical(input$project, NEW_PROJECT))

    # The project as stored, or an empty one for a new project.
    current <- reactive({
      req(input$project)
      if (is_new()) {
        return(list(project = list(acronym = "", title = "", description = "", funding_programme = "",
                                   status = "draft", application_date = NA, approval_date = NA,
                                   start_date = NA, end_date = NA),
                    funding = tables$funds_group[0, ], team = tables$works_on[0, ]))
      }
      list(project = as.list(tables$project[tables$project$acronym == input$project, ]),
           funding = tables$funds_group[tables$funds_group$project == input$project, ],
           team = tables$works_on[tables$works_on$project == input$project, ])
    })

    observeEvent(input$project, save_error(NULL))

    output$form <- renderUI({
      cur <- current()
      pr <- cur$project
      in_role <- \(r) cur$team$employee[cur$team$role == r]
      # Inactive staff are only offered on the projects they are already on.
      shown <- staff$active | staff$email %in% cur$team$employee
      people <- stats::setNames(staff$email[shown], staff_label[shown])
      budget_of <- \(g) {
        b <- cur$funding$budget[cur$funding$research_group == g]
        if (length(b) == 0) NA else b
      }
      tagList(
        layout_columns(
          col_widths = c(6, 6), fill = FALSE,
          card(
            card_header("Project"),
            if (is_new()) textInput(ns("acronym"), "Acronym", width = "100%", placeholder = "e.g. SMARTGRID")
            else p(class = "text-muted small mb-1", "The acronym identifies the project and cannot be changed."),
            textInput(ns("title"), "Title", value = pr$title, width = "100%"),
            textAreaInput(ns("description"), "Description", value = pr$description %|NA|% "",
                          width = "100%", rows = 3),
            layout_columns(
              col_widths = c(6, 6),
              selectizeInput(ns("programme"), "Funding programme", width = "100%",
                             choices = c("", programmes), selected = pr$funding_programme %|NA|% "",
                             options = list(create = TRUE, placeholder = "Choose or type a new one")),
              selectInput(ns("status"), "Stored status", choices = STATUSES, selected = pr$status, width = "100%")
            ),
            layout_columns(
              col_widths = c(6, 6),
              date_field(ns("application_date"), "Application date", pr$application_date),
              date_field(ns("approval_date"), "Approval date", pr$approval_date),
              date_field(ns("start_date"), "Start date", pr$start_date),
              date_field(ns("end_date"), "End date", pr$end_date)
            )
          ),
          card(
            card_header("Funding and team"),
            p(class = "text-muted small mb-1", "Budget per research group in EUR; leave empty for a group that does not fund it."),
            do.call(layout_columns, c(list(col_widths = rep(12 / length(groups), length(groups))),
              lapply(groups, \(g) numericInput(ns(paste0("budget_", g)), g, value = budget_of(g), min = 0, step = 1000)))),
            selectizeInput(ns("responsible"), "Responsible", width = "100%",
                           choices = c("Nobody" = "", people), selected = in_role("responsible")),
            selectizeInput(ns("researchers"), "Researchers", width = "100%", multiple = TRUE,
                           choices = people, selected = in_role("researcher")),
            selectizeInput(ns("support"), "Support", width = "100%", multiple = TRUE,
                           choices = people, selected = in_role("support"))
          )
        ),
        uiOutput(ns("message")),
        div(class = "d-flex gap-2 align-items-center mt-2",
            actionButton(ns("save"), if (is_new()) "Add project" else "Save changes", class = "btn-primary"),
            if (!is_new()) actionButton(ns("delete"), "Delete project", class = "btn-outline-danger"),
            span(class = "text-muted small", "Saving checks the business rules, then reloads the app."))
      )
    })

    output$message <- renderUI({
      err <- req(save_error())
      div(class = "alert alert-danger mb-0 mt-2",
          strong("Not saved, nothing has changed."),
          tags$pre(class = "mb-0 mt-2 small", style = "white-space: pre-wrap;", err))
    })

    # Writes through a fresh connection; returns the error message or NULL.
    write_db <- function(f) {
      tryCatch({
        con <- db_connect(db_path)
        tryCatch(f(con), finally = DBI::dbDisconnect(con))
        NULL
      }, error = conditionMessage)
    }

    observeEvent(input$save, {
      acronym <- if (is_new()) trimws(input$acronym %||% "") else input$project
      project <- list(acronym = acronym, title = input$title, description = input$description,
                      funding_programme = input$programme, status = input$status,
                      application_date = input$application_date, approval_date = input$approval_date,
                      start_date = input$start_date, end_date = input$end_date)
      funding <- dplyr::tibble(research_group = groups,
                               budget = purrr::map_dbl(groups, \(g) input[[paste0("budget_", g)]] %||% NA_real_))
      responsible <- input$responsible[nzchar(input$responsible %||% "")]
      team <- dplyr::tibble(
        employee = c(responsible, input$researchers, input$support),
        role = rep(c("responsible", "researcher", "support"),
                   c(length(responsible), length(input$researchers), length(input$support)))
      )
      err <- write_db(\(con) save_project(con, project, funding, team, new = is_new()))
      save_error(err)
      if (is.null(err)) on_change(acronym)
    })

    observeEvent(input$delete, {
      showModal(modalDialog(
        title = paste0("Delete ", input$project, "?"),
        easyClose = TRUE,
        footer = tagList(modalButton("Cancel"),
                         actionButton(ns("confirm_delete"), "Delete", class = "btn-danger")),
        p("The project, its funding, its team and its contacts are removed from the database. ",
          "To keep a copy, export the data first (Import / export).")
      ))
    })

    observeEvent(input$confirm_delete, {
      err <- write_db(\(con) delete_project(con, input$project))
      removeModal()
      save_error(err)
      if (is.null(err)) on_change(NULL)
    })
  })
}
