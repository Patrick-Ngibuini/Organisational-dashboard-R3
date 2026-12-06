# Overview tab (KPIs & export): the headline, three KPIs for the chosen groups and
# years, budget and approved applications per year, key contacts and partners
# going cold (Q1: contacts in at least N projects), Excel export.
# Built: headline_stats() -> headline, kpis() -> kpi_cards, kpi_years,
# kpi_approved, download_report (Q11), key_contacts_table() -> contacts_table (Q1),
# partner_runway() -> partner_table.
#
# Like every R/mod_*.R file this is a Shiny module: the UI function builds what
# one tab shows, the server function computes it. ns()/moduleServer() give every
# input and output a tab-specific id, so two tabs can both have e.g. a
# "category" input without clashing. The calculations themselves live in
# R/insights.R and R/derive.R, so they can be tested without Shiny.

kpi_card <- function(title, value, icon_name) {
  value_box(title = title, value = value, showcase = bsicons::bs_icon(icon_name),
            theme = bslib::value_box_theme(bg = "#EAF2F8", fg = "#12324D"))
}

#' Overview tab, UI: headline, year slider + export button, KPI cards, two yearly
#' bar charts and the table of partners without a running project.
#' @param years Range of years for the slider (from app.R).
mod_kpis_ui <- function(id, years) {
  ns <- NS(id)
  tagList(
    uiOutput(ns("headline")),
    layout_columns(
      fill = FALSE, col_widths = c(5, 7),
      sliderInput(ns("year_range"), "Years shown in the KPIs and charts", min = min(years), max = max(years),
                  value = range(years), step = 1, sep = "", width = "100%", ticks = FALSE),
      div(class = "pt-4 text-end", downloadButton(ns("download_report"), "Download report (Excel)"))
    ),
    uiOutput(ns("kpi_cards")),
    layout_columns(
      col_widths = c(6, 6),
      card(card_header("Budget per year"), plotly::plotlyOutput(ns("kpi_years"), height = "340px")),
      card(card_header("Approved applications per year"),
           plotly::plotlyOutput(ns("kpi_approved"), height = "340px"))
    ),
    p(class = "text-muted small",
      "A project funded by two research groups counts for both in the charts."),
    # Partners: who to keep warm, and who is going cold.
    layout_columns(
      col_widths = c(6, 6),
      card(
        card_header("Key contacts: in several of our projects"),
        div(class = "d-flex align-items-end gap-3",
            sliderInput(ns("min_projects"), "In at least … projects", min = 2, max = 5, value = 2,
                        step = 1, ticks = FALSE),
            div(class = "pb-3", actionButton(ns("show_contact"), "Show in the network", class = "btn-sm"))),
        DT::DTOutput(ns("contacts_table")),
        p(class = "text-muted small mb-0",
          "Click a contact to select them everywhere. The sidebar's research group, project status and ",
          "period filters decide which projects count (the year slider above does not).")
      ),
      card(card_header("Partners with no running project"), DT::DTOutput(ns("partner_table")))
    )
  )
}

#' Overview tab, server
#' @param tables Named list of all node and edge tables, from [read_all()].
#' @param projects_eff Reactive: projects with effective status and budget.
#' @param filtered_graph Reactive: the graph with the sidebar filters applied
#'   (for the key contacts).
#' @param group Reactive: research groups chosen in the sidebar.
#' @param ref_date Reactive: the sidebar's reference date ("today").
#' @param selected_node reactiveVal shared by all tabs; a key contact row click writes it.
#' @param nav_request reactiveVal from app.R: "Show in the network" asks for the
#'   Network tab, centred on the selected contact.
mod_kpis_server <- function(id, tables, projects_eff, filtered_graph, group, ref_date,
                            selected_node = reactiveVal(NULL), nav_request = reactiveVal(NULL)) {
  moduleServer(id, function(input, output, session) {
    # Numbers behind the headline: stored vs real status, idle staff.
    headline <- reactive(headline_stats(tables, projects_eff()))

    output$headline <- renderUI({
      h <- headline()
      div(
        class = "hero",
        div(class = "hero-line",
            "On paper ", span(class = "hero-num paper", h$stored_running), " projects are running. By their dates, ",
            span(class = "hero-num real", h$running), "."),
        div(class = "hero-sub",
            sprintf("%d of %d staff are on no running project, and %d of %d project records need correcting.",
                    h$idle, h$staff, h$mismatches, h$projects))
      )
    })

    kpis <- reactive({
      kpi_summary(projects_eff(), tables$funds_group, tables$participates_in,
                  group() %||% character(), input$year_range)
    })

    # Q11
    output$kpi_cards <- renderUI({
      k <- kpis()$cards
      layout_columns(
        fill = FALSE, col_widths = c(4, 4, 4),
        kpi_card("Budget (EUR, excl. rejected)", formatC(k$budget, format = "d", big.mark = ","), "currency-euro"),
        kpi_card("Approved applications", k$approved, "check2-circle"),
        kpi_card("External contacts", k$contacts, "people")
      )
    })

    # Q11
    output$kpi_years <- plotly::renderPlotly({
      d <- kpis()$years
      validate(need(nrow(d) > 0, "No research groups selected."))
      d |>
        dplyr::mutate(hover = sprintf("%s %d<br>EUR %s", research_group, year,
                                      formatC(budget, format = "d", big.mark = ","))) |>
        plotly::plot_ly(x = ~year, y = ~budget, color = ~research_group, colors = GROUP_COLOURS,
                        text = ~hover, hoverinfo = "text", textposition = "none", type = "bar") |>
        clean_layout(barmode = "stack", xaxis = list(title = "", dtick = 1),
                     yaxis = list(title = "EUR"), margin = list(l = 10, r = 10, t = 10, b = 50),
                     legend = list(orientation = "h", y = -0.25))
    })

    # Q11
    output$kpi_approved <- plotly::renderPlotly({
      d <- kpis()$years
      validate(need(nrow(d) > 0, "No research groups selected."))
      d |>
        dplyr::mutate(hover = sprintf("%s %d: %d approved", research_group, year, approved)) |>
        plotly::plot_ly(x = ~year, y = ~approved, color = ~research_group, colors = GROUP_COLOURS,
                        text = ~hover, hoverinfo = "text", textposition = "none", type = "bar") |>
        clean_layout(barmode = "stack", xaxis = list(title = "", dtick = 1),
                     yaxis = list(title = "Applications", dtick = 1),
                     margin = list(l = 10, r = 10, t = 10, b = 50),
                     legend = list(orientation = "h", y = -0.25))
    })

    # Q1: external contacts in at least N projects, most involved first.
    key_contacts <- reactive(key_contacts_table(filtered_graph(), min_projects = input$min_projects %||% 2))

    output$contacts_table <- DT::renderDT({
      d <- key_contacts()
      validate(need(nrow(d) > 0, "No contact is in that many of the projects shown."))
      d |>
        dplyr::transmute(Contact = contact, Company = company, Projects = involvement) |>
        DT::datatable(rownames = FALSE, selection = "single", class = "compact",
                      options = list(dom = "t", paging = FALSE, ordering = FALSE))
    })

    # Clicking a contact selects them everywhere (network highlight, details panel).
    selected_contact <- reactive({
      row <- input$contacts_table_rows_selected
      if (is.null(row) || row > nrow(key_contacts())) NULL else key_contacts()$id[row]
    })
    observeEvent(selected_contact(), selected_node(selected_contact()))

    observeEvent(input$show_contact, {
      centre <- selected_contact()
      if (is.null(centre)) {
        showNotification("Select a contact in the table first.", type = "message")
        return()
      }
      nav_request(list(tab = "Network", group = tables$research_group$abbreviation, view = "Partners",
                       centre = centre, at = Sys.time()))
    })

    # Partners where no project is running now, coldest first.
    output$partner_table <- DT::renderDT({
      partner_runway(tables, projects_eff(), ref_date()) |>
        dplyr::filter(running == 0) |>
        dplyr::transmute(Partner = company, Contacts = contacts,
                         `Last project ended` = as.character(last_end),
                         `Months without a running project` = months_since,
                         `In the pipeline` = pipeline) |>
        DT::datatable(rownames = FALSE, selection = "none", options = list(dom = "t", paging = FALSE))
    })

    # Q11
    output$download_report <- downloadHandler(
      filename = \() paste0("ree_report_", Sys.Date(), ".xlsx"),
      content = function(file) {
        k <- kpis()
        writexl::write_xlsx(list(
          KPIs = tidyr::pivot_longer(k$cards, dplyr::everything(),
                                     names_to = "kpi", values_to = "value"),
          `Per year` = k$years,
          Projects = k$projects
        ), file)
      }
    )
  })
}
