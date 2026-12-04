# People & skills tab.
# Built: leave_impact()/stand_ins() -> who could step in, collab_arcs() -> arc
# diagram, skill_coverage() -> skill_matrix (Q5), skill_use() -> skill_heatmap (Q10),
# availability() -> free_chart + free_staff (Q8).

mod_people_ui <- function(id, categories, people) {
  ns <- NS(id)
  navset_card_tab(
    height = "calc(100vh - 120px)",
    full_screen = TRUE,
    nav_panel(
      "Who could step in",
      layout_columns(
        fill = FALSE, col_widths = c(4, 8),
        selectInput(ns("leaver"), "If this person leaves", choices = people,
                    selected = if ("bram.wouters@example.org" %in% people) "bram.wouters@example.org" else people[1]),
        uiOutput(ns("leave_headline"))
      ),
      layout_columns(
        col_widths = c(6, 6),
        card(
          card_header("People who share projects (click a person)"),
          r2d3::d3Output(ns("arcs"), height = "340px"),
          p(class = "text-muted small",
            "Dashed black arcs end with the leaver; green rings mark the best stand-ins.")
        ),
        card(
          card_header("Best stand-ins by skill similarity"),
          DT::DTOutput(ns("stand_ins"))
        )
      ),
      p(class = "text-muted small",
        "Similarity compares skill levels, weighting rare skills more. It is a recommendation, ",
        "not a prediction: with 20 people there is nothing to train a model on.")
    ),
    # One skills view instead of two: where knowledge is fragile (left) and where
    # it is used right now (right), with one shared category filter.
    nav_panel(
      "Skills",
      layout_columns(
        fill = FALSE, col_widths = c(4, 4, 4),
        selectInput(ns("category"), "Skill category", choices = c("All", categories)),
        sliderInput(ns("max_holders"), "Rare = at most … holders", min = 1, max = 5, value = 1, step = 1),
        selectInput(ns("min_level"), "Best holder at least", choices = SKILL_LEVELS, selected = "expert")
      ),
      layout_columns(
        col_widths = c(6, 6),
        card(uiOutput(ns("skill_title")), plotly::plotlyOutput(ns("skill_matrix"), height = "420px"),
             p(class = "text-muted small",
               "Holders are active colleagues who have the skill at any level. ",
               "\"Best holder at least\" keeps a skill only when its strongest holder reaches that level.")),
        card(uiOutput(ns("heat_title")), plotly::plotlyOutput(ns("skill_heatmap"), height = "420px"),
             p(class = "text-muted small",
               "In use = held by someone on a project running at the reference date (the data does ",
               "not say which skills a project needs). Grey bars are holders on no running project. ",
               "Staff of the groups chosen in the sidebar; someone in several groups counts in each."))
      )
    ),
    nav_panel(
      "Free staff",
      layout_columns(
        fill = FALSE, col_widths = c(4, 8),
        sliderInput(ns("months"), "Look ahead (months)", min = 1, max = 12, value = 6, step = 1),
        p(class = "text-muted small pt-3",
          "Staff of the research groups chosen in the sidebar. Someone who works for several ",
          "groups counts in each of them, whatever their share.")
      ),
      uiOutput(ns("free_title")),
      layout_columns(
        col_widths = c(7, 5),
        card(
          card_header("When each person's project work ends"),
          plotly::plotlyOutput(ns("free_chart"), height = "420px")
        ),
        card(
          card_header("Free by the end of the window"),
          DT::DTOutput(ns("free_staff"))
        )
      ),
      p(class = "text-muted small",
        "A forecast from the planned end dates of running and approved projects. Submitted ",
        "applications and projects that do not exist yet are not counted. A project that only ",
        "starts after the window does not make someone busy; it is shown as their next project.")
    )
  )
}

#' People tab, server
#' @param tables Named list of all node and edge tables, from [read_all()].
#' @param projects_eff Reactive: projects with effective status and budget.
#' @param selected_node reactiveVal shared by all tabs; a person selected in the
#'   network becomes the "leaver" here, and a click in the arc diagram writes it.
#' @param group Reactive: research groups chosen in the sidebar.
#' @param ref_date Reactive: the sidebar's reference date ("today").
mod_people_server <- function(id, tables, projects_eff, selected_node, group, ref_date) {
  moduleServer(id, function(input, output, session) {
    leaver_name <- reactive(full_name(tables$employee, req(input$leaver)))

    # Skills lost, projects without a lead and exposed contacts for the leaver.
    leave_impact_r <- reactive(leave_impact(req(input$leaver), tables, projects_eff()))

    # Colleagues ranked by skill similarity to the leaver.
    stand_ins_r <- reactive(stand_ins(req(input$leaver), tables, projects_eff()))

    output$leave_headline <- renderUI({
      div(class = "pt-3", action_title(leave_headline(leaver_name(), leave_impact_r())))
    })

    # Arc diagram of shared projects, with the leaver and best stand-ins marked.
    arcs <- reactive(collab_arcs(tables, projects_eff()))

    # The arc diagram is custom D3 (www/arc_diagram.js), run through r2d3. A click
    # on a person comes back to R as input$arc_click (see the observer below).
    output$arcs <- r2d3::renderD3({
      a <- arcs()
      best <- utils::head(stand_ins_r()$email[stand_ins_r()$similarity > 0], 3)
      r2d3::r2d3(
        data = list(nodes = unname(purrr::pmap(a$nodes, list)),
                    links = unname(purrr::pmap(a$links, list)),
                    leaver = input$leaver, stand_ins = as.list(best)),
        script = here::here("www", "arc_diagram.js"),
        options = list(input_id = session$ns("arc_click"))
      )
    })

    output$stand_ins <- DT::renderDT({
      d <- stand_ins_r() |>
        dplyr::filter(similarity > 0) |>
        dplyr::transmute(Colleague = name, Similarity = round(100 * similarity),
                         `Shares` = shared, `Would still lack` = sub("^([^,]*, [^,]*),.*", "\\1", gaps),
                         Free = ifelse(free, "yes", "no")) |>
        utils::head(5)
      validate(need(nrow(d) > 0, "Nobody shares a skill with this person."))
      DT::datatable(d, rownames = FALSE, selection = "none", class = "compact stripe",
                    options = list(dom = "t", paging = FALSE, ordering = FALSE, scrollX = TRUE)) |>
        DT::formatStyle("Similarity", background = DT::styleColorBar(c(0, 100), "#9ecae1"),
                        backgroundSize = "100% 80%", backgroundRepeat = "no-repeat",
                        backgroundPosition = "center")
    })

    # Rare skills: people who hold the skills few colleagues have.
    skill_coverage <- reactive({
      cat <- if (identical(input$category, "All")) NULL else input$category
      rare_skills_table(tables, cat, input$max_holders, input$min_level)
    })

    output$skill_title <- renderUI({
      n <- nrow(skill_coverage())
      skills <- if (n == 0) "No skill rests" else if (n == 1) "1 skill rests" else sprintf("%d skills rest", n)
      holders <- if (input$max_holders == 1) "a single person" else sprintf("at most %d people", input$max_holders)
      action_title(sprintf("%s on %s", skills, holders))
    })

    # Q5
    output$skill_matrix <- plotly::renderPlotly({
      d <- skill_coverage()
      validate(need(nrow(d) > 0, "No skill matches these settings."))
      cells <- tables$has_skill |>
        dplyr::mutate(skill = as.character(skill)) |>
        dplyr::filter(skill %in% d$skill, employee %in% tables$employee$email[tables$employee$active]) |>
        dplyr::mutate(person = full_name(tables$employee, employee), score = as.integer(level))
      plotly::plot_ly(
        x = factor(cells$skill, levels = d$skill), y = cells$person, z = cells$score,
        type = "heatmap", xgap = 3, ygap = 3,
        text = paste(cells$person, "·", cells$skill, "·", cells$level), hoverinfo = "text",
        colorscale = list(c(0, "#deebf7"), c(0.33, "#9ecae1"), c(0.66, "#3182bd"), c(1, "#08519c")),
        zmin = 1, zmax = 4, colorbar = list(title = "Level", tickvals = 1:4, ticktext = SKILL_LEVELS)
      ) |>
        clean_layout(xaxis = list(title = ""), yaxis = list(title = ""))
    })

    # Q10: who uses each skill on a running project, per group, and who holds it
    # but is on no running project.
    # The category filter is shared with the rare skills card (Q5).
    skill_category <- reactive(if (identical(input$category, "All")) NULL else input$category)
    skill_use <- reactive({
      skills_on_running(tables, projects_eff(), skill_category(), group() %||% character())
    })
    skill_split <- reactive({
      skill_use_split(tables, projects_eff(), skill_category(), group() %||% character())
    })

    output$heat_title <- renderUI({
      action_title(skill_use_headline(skill_split(), ref_date(), skill_category()))
    })

    # Q10: heatmap of users per skill and group, next to bars of all holders.
    output$skill_heatmap <- plotly::renderPlotly({
      s <- skill_split()
      validate(need(nrow(s) > 0, "Nobody in the selected research groups holds a skill in this category."))
      groups <- sort(group())
      cells <- tidyr::expand_grid(skill = s$skill, research_group = groups) |>
        dplyr::left_join(skill_use(), by = c("skill", "research_group")) |>
        dplyr::mutate(people = dplyr::coalesce(people, 0L),
                      hover = paste0("<b>", skill, "</b> · ", research_group, "<br>",
                                     dplyr::coalesce(who, "nobody on a running project")))
      top_first <- list(categoryorder = "array", categoryarray = rev(s$skill), title = "")
      heat <- plotly::plot_ly(
        cells, x = ~factor(research_group, levels = groups), y = ~skill, z = ~people,
        type = "heatmap", xgap = 3, ygap = 3, showscale = FALSE,
        colorscale = list(c(0, "#f2f2f2"), c(1, "#08519c")), zmin = 0, zmax = max(1, cells$people),
        texttemplate = "%{z}", hovertext = ~hover, hoverinfo = "text"
      ) |>
        plotly::layout(xaxis = list(title = "", side = "top"), yaxis = top_first)
      bar_hover <- \(who, n, what) paste0(n, " ", what, ifelse(who == "", "", paste0("<br>", who)))
      bars <- plotly::plot_ly(s, y = ~skill, orientation = "h") |>
        plotly::add_bars(x = ~in_use, name = "On a running project", marker = list(color = "#08519c"),
                         hovertext = ~bar_hover(users, in_use, "on a running project"), hoverinfo = "text") |>
        plotly::add_bars(x = ~idle, name = "On no running project", marker = list(color = NEUTRAL_COLOUR),
                         hovertext = ~bar_hover(idle_who, idle, "on no running project"), hoverinfo = "text") |>
        plotly::layout(barmode = "stack", xaxis = list(title = "Holders", side = "top", dtick = 1),
                       yaxis = top_first)
      plotly::subplot(heat, bars, shareY = TRUE, widths = c(0.55, 0.45), margin = 0.02, titleX = TRUE) |>
        clean_layout(showlegend = TRUE, bargap = 0.35,
                     legend = list(orientation = "h", x = 1, xanchor = "right", y = -0.05,
                                   traceorder = "normal"),
                     margin = list(l = 10, r = 10, t = 40, b = 10))
    })

    # Q8: when each employee of the selected groups runs out of project work.
    availability <- reactive({
      staff_availability(tables, projects_eff(), group() %||% character(), input$months, ref_date())
    })
    free_staff <- reactive(dplyr::filter(availability(), status != "busy"))
    free_until <- reactive(window_end(ref_date(), input$months))

    output$free_title <- renderUI({
      chosen <- group() %||% character()
      who <- if (setequal(chosen, tables$research_group$abbreviation)) "" else paste(chosen, collapse = " + ")
      action_title(availability_headline(availability(), free_until(), who))
    })

    # Q8: one bar per person from the reference date to the end of their last project.
    output$free_chart <- plotly::renderPlotly({
      d <- availability()
      validate(need(nrow(d) > 0, "No active staff in the selected research groups."))
      day_ms <- 86400000
      ref <- as.Date(ref_date())
      d <- d |>
        dplyr::mutate(
          start_ms = as.numeric(ref) * day_ms,
          length_ms = as.numeric(free_from - ref) * day_ms,
          label = ifelse(status == "free now", "free now", sub("^busy until", "busy to", when)),
          hover = paste0("<b>", name, "</b> · ", groups, "<br>", when,
                         ifelse(is.na(projects), "", paste0("<br>on: ", projects)),
                         ifelse(is.na(next_project), "", paste0("<br>next: ", next_project)))
        )
      traces <- list(
        list(status = "free in window", name = "Free by window end", colour = "#0072B2"),
        list(status = "busy", name = "Still busy after it", colour = NEUTRAL_COLOUR)
      )
      p <- plotly::plot_ly()
      for (t in traces) {
        rows <- d[d$status == t$status, ]
        if (nrow(rows) == 0) next
        p <- plotly::add_bars(p, data = rows, y = ~name, x = ~length_ms, base = ~start_ms,
                              orientation = "h", name = t$name, marker = list(color = t$colour),
                              text = ~label, textposition = "outside", cliponaxis = FALSE,
                              textfont = list(color = "#555555"),
                              hovertext = ~hover, hoverinfo = "text")
      }
      now <- d[d$status == "free now", ]
      if (nrow(now) > 0) {
        p <- plotly::add_trace(p, data = now, y = ~name, x = ~start_ms, name = "Free now", type = "scatter",
                                 marker = list(color = "#0072B2", size = 10, symbol = "diamond"),
                                 text = ~label, textposition = "middle right", mode = "markers+text",
                                 textfont = list(color = "#555555"),
                                 hovertext = ~hover, hoverinfo = "text")
      }
      end_ms <- as.numeric(free_until()) * day_ms
      p |>
        clean_layout(
          barmode = "overlay", bargap = 0.4, showlegend = TRUE,
          margin = list(l = 10, r = 110, t = 30, b = 10),
          xaxis = list(type = "date", title = ""),
          yaxis = list(title = "", categoryorder = "array", categoryarray = rev(d$name)),
          legend = list(orientation = "h", y = -0.08),
          shapes = list(list(type = "line", layer = "below", x0 = end_ms, x1 = end_ms, y0 = 0, y1 = 1, yref = "paper",
                             line = list(color = ACCENT_COLOUR, dash = "dash", width = 1.5))),
          annotations = list(list(x = end_ms, y = 1, yref = "paper", yanchor = "bottom",
                                  text = paste("window ends", free_until()), showarrow = FALSE,
                                  font = list(size = 12, color = "#555555")))
        )
    })

    # Q8: names of the people who are free by the end of the window.
    output$free_staff <- DT::renderDT({
      d <- free_staff()
      validate(need(nrow(d) > 0, "Nobody is free by the end of the window."))
      d |>
        dplyr::transmute(Name = name, Groups = groups,
                         `Free from` = ifelse(status == "free now", "now", as.character(free_from)),
                         `Next project` = dplyr::coalesce(next_project, "")) |>
        DT::datatable(rownames = FALSE, selection = "none", class = "compact stripe",
                      options = list(dom = "t", paging = FALSE, ordering = FALSE, scrollX = TRUE))
    })

    # (Suggested collaborations was a separate view; it was cut to keep the dashboard
    # focused. suggest_collaborations() and backtest_suggestions() in R/insights.R
    # stay tested. Who is free now is also shown in the stand-ins and the Start search.)

    # Clicking a person makes them the leaver and the shared selection.
    observeEvent(input$arc_click, {
      updateSelectInput(session, "leaver", selected = input$arc_click)
      selected_node(paste0("emp:", input$arc_click))
    })

    # A person selected elsewhere (e.g. in the network) becomes the leaver.
    observe({
      id <- selected_node()
      req(id, startsWith(id, "emp:"))
      email <- sub("^emp:", "", id)
      req(email %in% tables$employee$email[tables$employee$active], email != input$leaver)
      updateSelectInput(session, "leaver", selected = email)
    })
  })
}
