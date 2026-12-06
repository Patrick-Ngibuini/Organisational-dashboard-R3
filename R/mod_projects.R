# Projects tab (colours come from R/theme.R).
# Built: status_check() -> check_table (Q3), budget_split() -> budget_bar (Q6),
# timeline_data() -> timeline (Q4). An Apply button on a Status check row asks
# for confirmation, writes the new status to the database and reloads the app.
# Edit project is its own module (R/mod_edit.R).

#' Apply buttons for one Status check row (HTML, for a table with escape = FALSE)
#'
#' A click sends `list(project, status)` to `input_id` and does not select the row.
#' @param status The stored status.
#' @param fix_to The statuses to offer, from [status_check_table()].
fix_buttons_html <- function(acronym, status, fix_to, input_id) {
  label <- if (status != "submitted") paste("Set to", fix_to)
           else ifelse(fix_to == "rejected", "Reject", paste0("Approve (", fix_to, ")"))
  esc <- htmltools::htmlEscape
  paste(sprintf(
    paste0('<button type="button" class="btn btn-sm btn-outline-primary me-1 mb-1" ',
           'data-project="%s" data-status="%s" onclick="event.stopPropagation(); ',
           "Shiny.setInputValue('%s', {project: this.dataset.project, status: this.dataset.status}, ",
           "{priority: 'event'});\">%s</button>"),
    esc(acronym, TRUE), esc(fix_to, TRUE), input_id, esc(label)
  ), collapse = "")
}

mod_projects_ui <- function(id, programmes) {
  ns <- NS(id)
  # One view at a time, so each chart can use the full height of the window.
  navset_card_tab(
    id = ns("view"),
    height = "calc(100vh - 120px)",
    full_screen = TRUE,
    nav_panel(
      "Timeline",
      uiOutput(ns("timeline_title")),
      plotly::plotlyOutput(ns("timeline"), height = "100%")
    ),
    nav_panel(
      "Budget split",
      selectInput(ns("programme"), "Funding programme", choices = programmes,
                  selected = programmes, multiple = TRUE),
      uiOutput(ns("budget_title")),
      plotly::plotlyOutput(ns("budget_bar"), height = "100%")
    ),
    nav_panel(
      "Status check",
      uiOutput(ns("check_title")),
      DT::DTOutput(ns("check_table"))
    ),
    nav_panel("Edit project", value = "edit", mod_edit_ui(ns("edit")))
  )
}

#' Projects tab, server
#' @param tables Named list of all node and edge tables, from [read_all()].
#' @param projects_eff Reactive: projects with effective status and budget.
#' @param selected_node reactiveVal shared by all tabs; a row click here writes
#'   it, and the timeline outlines the selected project.
#' @param group,period,status_filter Reactives with the sidebar filters.
#' @param ref_date Reactive: the sidebar's reference date, drawn as "today" on the timeline.
#' @param db_path The app database that Apply writes to; `NULL` shows the
#'   Status check without Apply buttons.
#' @param on_change Function called after the database changed (a status
#'   applied, a project saved or deleted), to reload the app with the new data
#'   (app.R); takes the acronym to reopen in Edit project, or nothing.
#' @param nav_request reactiveVal: a request with `$edit` opens Edit project on
#'   that project.
mod_projects_server <- function(id, tables, projects_eff, selected_node, group, period, status_filter,
                                ref_date = reactive(Sys.Date()), db_path = NULL,
                                on_change = function(edit = NULL) NULL, nav_request = reactiveVal(NULL)) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # Edit project needs the database; without one the view stays empty.
    if (!is.null(db_path)) {
      mod_edit_server("edit", tables, db_path, on_change, selected_node, nav_request)
    }
    observeEvent(nav_request(), {
      if (!is.null(nav_request()$edit)) nav_select("view", "edit")
    })
    # Projects whose stored status contradicts their dates, with the correction.
    status_check <- reactive(status_check_table(projects_eff()))

    output$check_title <- renderUI({
      action_title(sprintf("%d of %d projects have a status their dates contradict",
                 nrow(status_check()), nrow(projects_eff())))
    })

    # Q3
    output$check_table <- DT::renderDT({
      # Stored and real status as coloured chips, in the same colours as every chart.
      d <- status_check() |>
        dplyr::transmute(Project = acronym, `Stored status` = status_chip_html(status),
                         `Status by its dates` = status_chip_html(eff_status),
                         Correction = correction, Why = mismatch_reason,
                         Apply = purrr::pmap_chr(list(acronym, status, fix_to), fix_buttons_html,
                                                 input_id = ns("apply")))
      if (is.null(db_path)) d$Apply <- NULL
      d |>
        DT::datatable(selection = "single", rownames = FALSE, escape = FALSE,
                      options = list(dom = "t", paging = FALSE, ordering = FALSE))
    })

    # Apply (Q3): confirm, then write the status and reload. Only a status the
    # current table offers for that project is accepted.
    pending_fix <- reactiveVal(NULL)

    observeEvent(input$apply, {
      fix <- input$apply
      row <- status_check() |> dplyr::filter(acronym == fix$project)
      req(nrow(row) == 1, fix$status %in% row$fix_to[[1]])
      pending_fix(list(project = row$acronym, from = row$status, to = fix$status))
      showModal(modalDialog(
        title = paste0("Change the status of ", row$acronym, "?"),
        easyClose = TRUE,
        footer = tagList(modalButton("Cancel"),
                         actionButton(ns("confirm_apply"), "Apply", class = "btn-primary")),
        p(HTML(paste0("Stored status ", status_chip_html(row$status), " becomes ",
                      status_chip_html(fix$status), "."))),
        p(class = "text-muted small mb-0",
          sprintf("%s (reference date %s). This changes the database; the app reloads ", row$mismatch_reason, ref_date()),
          "afterwards. To keep the current data, export it first (Import / export).")
      ))
    })

    observeEvent(input$confirm_apply, {
      fix <- req(pending_fix())
      err <- tryCatch({
        con <- db_connect(db_path)
        tryCatch(set_project_status(con, fix$project, fix$to), finally = DBI::dbDisconnect(con))
        NULL
      }, error = conditionMessage)
      pending_fix(NULL)
      removeModal()
      if (is.null(err)) on_change()
      else showNotification(paste("Status not changed:", err), type = "error", duration = NULL)
    })

    # Budget per group for the chosen programmes and statuses.
    budget_split <- reactive({
      budget_split_table(projects_eff(), tables$funds_group,
                         input$programme %||% character(), status_filter(), hide_rejected = FALSE)
    })

    output$budget_title <- renderUI({
      d <- budget_split()
      if (nrow(d) == 0) return(action_title("No projects match the selection"))
      top <- d |> dplyr::summarise(total = sum(budget), .by = research_group) |>
        dplyr::slice_max(total, n = 1, with_ties = FALSE)
      action_title(sprintf("%s receives the largest share: EUR %s", top$research_group,
                 formatC(top$total, format = "d", big.mark = ",")))
    })

    # Q6: one colour per research group, projects separated by white lines and
    # named inside their block (blocks too small for a name stay unlabelled).
    output$budget_bar <- plotly::renderPlotly({
      d <- budget_split()
      validate(need(nrow(d) > 0, "No projects match the selected programmes and statuses."))
      d |>
        dplyr::mutate(research_group = factor(research_group, levels = unique(research_group)),
                      label = sprintf("%s  EUR %sk", project, formatC(budget / 1000, format = "d", big.mark = ",")),
                      hover = sprintf("%s<br>%s · %s<br>EUR %s", project, funding_programme,
                                      eff_status, formatC(budget, format = "d", big.mark = ","))) |>
        plotly::plot_ly(x = ~research_group, y = ~budget, color = ~research_group,
                        text = ~label, textposition = "inside", insidetextanchor = "middle",
                        textfont = list(color = "#FFFFFF", size = 13),
                        hovertext = ~hover, hoverinfo = "text", type = "bar", colors = GROUP_COLOURS,
                        marker = list(line = list(color = "#FFFFFF", width = 2))) |>
        clean_layout(barmode = "stack", showlegend = FALSE,
                     uniformtext = list(minsize = 10, mode = "hide"),
                     xaxis = list(title = ""), yaxis = list(title = "Budget (EUR)"))
    })

    # Dated projects for the chosen groups and period; marks the selected project.
    timeline_data <- reactive({
      timeline_table(projects_eff(), tables$funds_group, group() %||% character(),
                     period(), selected_node())
    })

    # The title is the takeaway ("next to end: ..."), not a label, so the chart
    # answers a question before anyone reads the axes.
    output$timeline_title <- renderUI({
      d <- timeline_data()
      nxt <- projects_eff() |>
        dplyr::filter(eff_status %in% c("running", "approved"), !is.na(end_date)) |>
        dplyr::slice_min(end_date, n = 1, with_ties = FALSE)
      action_title(if (nrow(nxt) == 0) sprintf("%d projects shown; none is running", nrow(d))
         else sprintf("%d projects shown; next to end: %s on %s", nrow(d), nxt$acronym, nxt$end_date))
    })

    # Q4
    output$timeline <- plotly::renderPlotly({
      d <- timeline_data()
      validate(need(nrow(d) > 0, "No dated projects match the selected groups and period."))
      # Plotly has no Gantt chart: draw horizontal bars that start at start_date
      # (base) and are as long as the project, in milliseconds on a date axis.
      day_ms <- 86400000
      d <- d |>
        dplyr::mutate(
          acronym = factor(acronym, levels = rev(acronym)),  # earliest on top
          start_ms = as.numeric(start_date) * day_ms,
          length_ms = as.numeric(end_date - start_date) * day_ms,
          hover = paste0("<b>", acronym, "</b> · ", title,
                         "<br>", start_date, " to ", end_date,
                         "<br>status: ", eff_status,
                         ifelse(status_mismatch, paste0(" (", mismatch_reason, ")"), ""),
                         "<br>groups: ", dplyr::coalesce(groups, "none")),
          # English month names whatever the computer's language (format() would say "mrt").
          label = paste("ends", month.abb[as.integer(format(end_date, "%m"))], format(end_date, "%Y")),
          outline = ifelse(selected, "#000000", "rgba(0,0,0,0)"),
          outline_width = ifelse(selected, 3, 0)
        )
      plotly::plot_ly(d, type = "bar", orientation = "h", y = ~acronym, x = ~length_ms,
                      base = ~start_ms, color = ~eff_status, colors = STATUS_COLOURS,
                      text = ~label, textposition = "outside", cliponaxis = FALSE,
                      textfont = list(color = "#555555"),
                      hovertext = ~hover, hoverinfo = "text",
                      marker = list(line = list(color = ~outline, width = ~outline_width))) |>
        clean_layout(barmode = "overlay", margin = list(l = 10, r = 90, t = 30, b = 10),
                     xaxis = list(type = "date", title = ""), yaxis = list(title = ""),
                     legend = list(orientation = "h", y = -0.1),
                     # "Today" = the reference date: bars left of it have ended.
                     shapes = list(list(type = "line", xref = "x", yref = "paper",
                                        x0 = as.numeric(ref_date()) * day_ms, x1 = as.numeric(ref_date()) * day_ms,
                                        y0 = 0, y1 = 1, line = list(color = ACCENT_COLOUR, width = 2, dash = "dash"))),
                     annotations = list(list(x = as.numeric(ref_date()) * day_ms, y = 1, xref = "x", yref = "paper",
                                             yanchor = "bottom", showarrow = FALSE,
                                             text = paste("today:", format(ref_date())),
                                             font = list(size = 12, color = ACCENT_COLOUR))))
    })

    # Row click -> selected_node (state only, no output values computed here)
    observeEvent(input$check_table_rows_selected, {
      row <- input$check_table_rows_selected
      selected_node(paste0("proj:", status_check()$acronym[row]))
    })
  })
}
