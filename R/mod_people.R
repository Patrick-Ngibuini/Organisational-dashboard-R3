# People & skills tab.
# Built: leave_impact()/stand_ins() -> who could step in, collab_arcs() -> arc
# diagram, skill_coverage() -> skill_matrix (Q5), free_staff() -> free_staff (Q8),
# skill_use() -> skill_heatmap (Q10), suggest_collaborations() -> suggestions.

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
    nav_panel(
      "Rare skills",
      layout_columns(
        fill = FALSE, col_widths = c(4, 4, 4),
        selectInput(ns("category"), "Skill category", choices = c("All", categories)),
        sliderInput(ns("max_holders"), "At most … holders", min = 1, max = 5, value = 1, step = 1),
        selectInput(ns("min_level"), "Best holder at least", choices = SKILL_LEVELS, selected = "expert")
      ),
      uiOutput(ns("skill_title")),
      plotly::plotlyOutput(ns("skill_matrix"), height = "320px")
    ),
    nav_panel(
      "Skills in use",
      selectInput(ns("heat_category"), "Skill category", choices = c("All", categories)),
      uiOutput(ns("heat_title")),
      plotly::plotlyOutput(ns("skill_heatmap"), height = "380px")
    ),
    nav_panel(
      "Suggested collaborations",
      uiOutput(ns("suggest_title")),
      DT::DTOutput(ns("suggestions")),
      uiOutput(ns("backtest_note"))
    ),
    nav_panel(
      "Free staff",
      sliderInput(ns("months"), "Look ahead (months)", min = 1, max = 12, value = 6, step = 1),
      uiOutput(ns("free_title")),
      DT::DTOutput(ns("free_staff"))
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
      d <- skill_coverage()
      action_title(sprintf("%d skill%s rest on at most %d person%s", nrow(d), if (nrow(d) == 1) "" else "s",
                 input$max_holders, if (input$max_holders == 1) "" else "s"))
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

    # Q10: people on projects running at the reference date, by skill and group.
    skill_use <- reactive({
      cat <- if (identical(input$heat_category, "All")) NULL else input$heat_category
      skills_on_running(tables, projects_eff(), cat)
    })

    output$heat_title <- renderUI({
      d <- skill_use()
      action_title(if (nrow(d) == 0) sprintf("No project is running on %s", ref_date())
         else sprintf("%d skills are in use on projects running on %s",
                      dplyr::n_distinct(d$skill), ref_date()))
    })

    # Q10
    output$skill_heatmap <- plotly::renderPlotly({
      d <- skill_use()
      validate(need(nrow(d) > 0, "No project is running on this date. Try an earlier reference date."))
      groups <- sort(unique(tables$member_of$research_group))
      full <- tidyr::complete(d, skill, research_group = groups, fill = list(people = 0))
      plotly::plot_ly(
        x = factor(full$research_group, levels = groups), y = full$skill, z = full$people,
        type = "heatmap", xgap = 3, ygap = 3,
        text = ifelse(full$people > 0, full$who, "nobody"), hoverinfo = "text",
        colorscale = list(c(0, "#f2f2f2"), c(1, "#08519c")), zmin = 0,
        colorbar = list(title = "People", tickformat = "d")
      ) |>
        clean_layout(xaxis = list(title = ""), yaxis = list(title = ""))
    })

    # Link prediction: pairs who never shared a project but have similar skills and
    # common colleagues. The backtest says how well that works on past data.
    suggestions <- reactive(suggest_collaborations(tables, projects_eff(), group() %||% character()))
    backtest <- reactive(backtest_suggestions(tables, projects_eff()))

    output$suggest_title <- renderUI(action_title("People who have never worked together but probably should"))

    output$suggestions <- DT::renderDT({
      suggestions() |>
        dplyr::transmute(Pair = paste(name_a, "+", name_b), Score = round(100 * score),
                         `Shared skills` = shared_skills, `Colleagues in common` = via) |>
        utils::head(10) |>
        DT::datatable(rownames = FALSE, selection = "none", class = "compact stripe",
                      options = list(dom = "t", paging = FALSE, ordering = FALSE)) |>
        DT::formatStyle("Score", background = DT::styleColorBar(c(0, 100), "#9ecae1"),
                        backgroundSize = "100% 80%", backgroundRepeat = "no-repeat",
                        backgroundPosition = "center")
    })

    output$backtest_note <- renderUI({
      b <- backtest()
      p(class = "text-muted small pt-2", if (is.na(b$auc)) "Not enough history for a backtest." else sprintf(
        paste("Backtest: using only projects before 2024, a pair that really started working together later",
              "ranks above a pair that never did in %.0f%% of cases (%d real new pairs vs %d others;",
              "50%% is chance). With 20 people this is a hint, not a prediction."),
        100 * b$auc, b$positives, b$negatives))
    })

    # Employees without an open project in the coming months.
    free_staff <- reactive({
      free_staff_table(tables, projects_eff(), group() %||% character(), input$months, ref_date())
    })

    output$free_title <- renderUI({
      d <- free_staff()
      action_title(sprintf("%d people have no running project within %d months", nrow(d), input$months))
    })

    # Q8
    output$free_staff <- DT::renderDT({
      free_staff() |>
        dplyr::transmute(Name = name, Group = group, Availability = when) |>
        DT::datatable(rownames = FALSE, selection = "none", options = list(dom = "t", paging = FALSE))
    })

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
