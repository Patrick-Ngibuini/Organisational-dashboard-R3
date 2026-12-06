# Network tab.
# Graph (Q2): click a node -> details panel (writes selected_node); double-click ->
# ego view (that node + direct neighbours).
# (Key contacts, Q1, moved to the Overview tab.)
# What if a project ends (Q7): sim_result() -> sim_network.
# Shortest path (Q9): shortest_path() -> path_steps, path_network.
# Network model: network_communities() can colour people by detected community.

NODE_TYPES <- c("employee", "group", "skill", "project", "company", "department", "contact")

# A few meaningful views instead of seven checkboxes.
NODE_PRESETS <- list(
  "People and projects" = c("employee", "group", "project"),
  # Groups too, so a partner's view shows which of our groups the projects belong to (Q2).
  "Partners" = c("group", "project", "company", "department", "contact"),
  "People and skills" = c("employee", "group", "skill"),
  "Everything" = NODE_TYPES
)

# Shape tells the type; colour tells the research group (people, groups) or the
# project status (projects). Everything else is grey.
NODE_SHAPES <- c(employee = "dot", group = "diamond", skill = "triangle", project = "square",
                 company = "star", department = "dot", contact = "dot")

OUTCOME_COLOURS <- c("still linked" = "#009E73", "pipeline only" = "#F0E442", "no link left" = "#D55E00")

style_nodes <- function(nodes, projects_eff, centre = NULL, communities = NULL) {
  status <- stats::setNames(projects_eff$eff_status, paste0("proj:", projects_eff$acronym))
  comm_colour <- rep(NA_character_, nrow(nodes))
  if (!is.null(communities)) {
    comm <- stats::setNames(communities$community, paste0("emp:", communities$email))
    comm_colour <- COMMUNITY_COLOURS[pmin(unname(comm[nodes$id]), length(COMMUNITY_COLOURS))]
  }
  nodes |>
    dplyr::mutate(
      shape = unname(NODE_SHAPES[type]),
      color = dplyr::case_when(
        type == "employee" & !is.na(comm_colour) ~ comm_colour,
        type %in% c("employee", "group") ~ group_colour(group),
        type == "project" ~ status_colour(unname(status[id])),
        TRUE ~ NEUTRAL_COLOUR
      ),
      title = paste0("<b>", label, "</b><br>", type),
      size = ifelse(id == (centre %||% ""), 44, ifelse(type %in% c("group", "company"), 32, 22))
    ) |>
    dplyr::select(id, label, shape, color, title, size)
}

legend_chip <- function(colour, text) {
  tags$span(class = "me-3", tags$span(style = sprintf("color:%s;font-size:1.2em", colour), "●"), " ", text)
}

# Edge types in plain words for the shortest path ("works_on: researcher" ->
# "works on as researcher", "funds_group: 90000" -> "funded with EUR 90,000").
relation_text <- function(relation) {
  type <- sub(":.*$", "", relation)
  attr <- ifelse(grepl(":", relation), trimws(sub("^[^:]*:", "", relation)), "")
  money <- suppressWarnings(as.numeric(attr))
  dplyr::case_when(
    type == "works_on" ~ paste("works on as", attr),
    type == "funds_group" ~ paste("funded with EUR", formatC(money, format = "d", big.mark = ",")),
    type == "participates_in" ~ paste0("partner contact (", gsub("_", " ", attr), ")"),
    type == "member_of" ~ paste0("member (", attr, ")"),
    type == "has_skill" ~ paste0("has the skill (", attr, ")"),
    type == "works_at" ~ "works at",
    type == "part_of" ~ "part of",
    TRUE ~ gsub("_", " ", relation)
  )
}

# One legend block: its heading and items stay together when the row wraps.
legend_group <- function(heading, ...) {
  tags$span(class = "legend-group", tags$b(heading), ...)
}

mod_network_ui <- function(id, projects, people) {
  ns <- NS(id)
  navset_card_tab(
    height = "calc(100vh - 120px)",
    full_screen = TRUE,
    nav_panel(
      "Network",
      layout_columns(
        col_widths = c(9, 3),
        div(
          div(class = "net-controls d-flex flex-wrap justify-content-between align-items-center gap-2",
              radioButtons(ns("view"), NULL, choices = names(NODE_PRESETS), inline = TRUE),
              div(class = "d-flex align-items-center gap-3",
                  checkboxInput(ns("by_community"), "Colour people by detected community", FALSE),
                  actionButton(ns("reset_ego"), "Show whole network", class = "btn-sm"))),
          div(class = "text-muted small", textOutput(ns("view_label"), inline = TRUE)),
          visNetwork::visNetworkOutput(ns("network"), height = "calc(100vh - 380px)"),
          # A real legend: the same colours as every other tab (R/theme.R).
          div(class = "legend-row pt-2",
              legend_group("Research groups", purrr::imap(GROUP_COLOURS, \(col, g) legend_chip(col, g))),
              legend_group("Projects", purrr::map(c("running", "approved", "submitted", "finished"),
                                                  \(s) legend_chip(STATUS_COLOURS[[s]], s))),
              legend_group("Shapes", span("● person · ◆ group · ■ project · ★ company · ▲ skill")),
              legend_group("Lines", span("dashed = project not (yet) approved")))
        ),
        card(card_header("Details"), uiOutput(ns("ego_panel")))
      )
    ),
    nav_panel(
      "Shortest path",
      layout_columns(
        fill = FALSE, col_widths = c(3, 3, 4, 2),
        selectInput(ns("person_a"), "From", choices = people),
        selectInput(ns("person_b"), "To", choices = people, selected = people[length(people)]),
        selectInput(ns("path_mode"), "Path definition", choices = PATH_MODES),
        div(class = "pt-4", actionButton(ns("find_path"), "Find path", class = "btn-primary"))
      ),
      uiOutput(ns("path_title")),
      # Wrapped in a plain div so the chain keeps its height instead of filling the card.
      div(visNetwork::visNetworkOutput(ns("path_network"), height = "200px")),
      uiOutput(ns("path_steps"))
    ),
    nav_panel(
      "What if a project ends?",
      layout_columns(
        fill = FALSE, col_widths = c(4, 4, 4),
        selectInput(ns("sim_project"), "Project", choices = projects),
        dateInput(ns("sim_end"), "Ends on"),
        div(class = "pt-4", actionButton(ns("simulate"), "Simulate", class = "btn-primary"))
      ),
      uiOutput(ns("sim_title")),
      layout_columns(
        col_widths = c(7, 5),
        visNetwork::visNetworkOutput(ns("sim_network"), height = "380px"),
        DT::DTOutput(ns("sim_table"))
      ),
      div(class = "small text-muted",
          legend_chip(OUTCOME_COLOURS[["still linked"]], "still linked"),
          legend_chip(OUTCOME_COLOURS[["pipeline only"]], "pipeline only (approved or submitted)"),
          legend_chip(OUTCOME_COLOURS[["no link left"]], "no link left"))
    )
  )
}

#' Network tab, server
#' @param tables Named list from [read_all()].
#' @param projects_eff,filtered_graph Reactives from the main server; the graph
#'   already has the sidebar filters (status, period, group) applied.
#' @param selected_node reactiveVal shared by all tabs: a click in the graph or a
#'   row in the contacts table writes it; the graph highlights whatever it holds.
#' @param ref_date Reactive reference date.
#' @param nav_request reactiveVal from app.R: another tab asks to show a `view`
#'   preset and/or focus on a `centre` node (e.g. "Show energy partners").
mod_network_server <- function(id, tables, projects_eff, filtered_graph, selected_node, ref_date,
                               nav_request = reactiveVal(NULL)) {
  moduleServer(id, function(input, output, session) {
    ego_center <- reactiveVal(NULL)

    # A jump from another tab: set the view preset and the focus node.
    observeEvent(nav_request(), {
      r <- nav_request()
      req(identical(r$tab, "Network"))
      if (!is.null(r$view)) updateRadioButtons(session, "view", selected = r$view)
      ego_center(r$centre)
      if (!is.null(r$centre)) selected_node(r$centre)
    })

    # Who works with whom -> detected communities (unsupervised, Louvain).
    communities <- reactive(network_communities(tables, projects_eff()))

    # Sidebar filters -> view preset -> ego view.
    ego_graph_r <- reactive({
      g <- filtered_graph()
      types <- NODE_PRESETS[[input$view %||% names(NODE_PRESETS)[1]]]
      g$nodes <- dplyr::filter(g$nodes, type %in% types)
      g$edges <- dplyr::filter(g$edges, from %in% g$nodes$id, to %in% g$nodes$id)
      # A company only touches its departments, so its ego view follows the chain
      # company -> departments -> contacts -> projects -> research groups (Q2).
      centre <- ego_center()
      if (startsWith(centre %||% "", "comp:")) company_ego(g, centre) else ego_graph(g, centre)
    })

    output$view_label <- renderText({
      g <- ego_graph_r()
      centre <- if (is.null(ego_center())) "Whole network" else paste("Neighbourhood of", ego_center())
      sprintf("%s: %d nodes, %d links. Click a node for details, double-click to focus on it.",
              centre, nrow(g$nodes), nrow(g$edges))
    })

    # Q2: fixed layout (computed once per filter change), no live physics.
    output$network <- visNetwork::renderVisNetwork({
      g <- ego_graph_r()
      nodes <- style_nodes(g$nodes, projects_eff(), ego_center(),
                           if (isTRUE(input$by_community)) communities() else NULL)
      is_budget <- g$edges$type == "funds_group"
      attr_txt <- g$edges$attr
      attr_txt[is_budget] <- paste0("EUR ", formatC(as.numeric(attr_txt[is_budget]),
                                                    format = "d", big.mark = ","))
      edges <- g$edges |>
        dplyr::mutate(
          title = ifelse(is.na(attr_txt), type, paste0(type, ": ", attr_txt)),
          dashes = !is.na(eff_status) & eff_status %in% c("submitted", "draft", "rejected")
        ) |>
        dplyr::select(from, to, title, dashes)

      # visNetwork runs in the browser; these small JavaScript callbacks send the
      # clicked node id back to R as input$network_click / input$network_dblclick.
      ns <- session$ns
      visNetwork::visNetwork(nodes, edges) |>
        # Kamada-Kawai spreads the nodes more evenly than Fruchterman-Reingold, so
        # fewer labels overlap.
        visNetwork::visIgraphLayout(layout = "layout_with_kk", randomSeed = 42) |>
        visNetwork::visOptions(highlightNearest = list(enabled = TRUE, degree = 1)) |>
        visNetwork::visEdges(color = list(color = "#D0D0D0", highlight = ACCENT_COLOUR)) |>
        visNetwork::visNodes(borderWidth = 2, color = list(border = "#FFFFFF"),
                             shadow = list(enabled = TRUE, size = 6, x = 0, y = 2),
                             font = list(size = 30, color = "#1F2A44", strokeWidth = 6, strokeColor = "#FFFFFF")) |>
        visNetwork::visEvents(
          click = sprintf(
            "function(p) { Shiny.setInputValue('%s', p.nodes.length ? p.nodes[0] : null, {priority: 'event'}); }",
            ns("network_click")),
          doubleClick = sprintf(
            "function(p) { if (p.nodes.length) Shiny.setInputValue('%s', p.nodes[0], {priority: 'event'}); }",
            ns("network_dblclick"))
        )
    })

    # observeEvent: store network click -> selected_node
    observeEvent(input$network_click, selected_node(input$network_click), ignoreNULL = FALSE)

    observeEvent(input$network_dblclick, {
      ego_center(input$network_dblclick)
      selected_node(input$network_dblclick)
    })
    observeEvent(input$reset_ego, ego_center(NULL))

    # observe: highlight on network (proxy), e.g. when a table row sets selected_node.
    observe({
      id <- selected_node()
      req(id, id %in% ego_graph_r()$nodes$id)
      visNetwork::visNetworkProxy(session$ns("network")) |>
        visNetwork::visSelectNodes(id = id)
    })

    output$ego_panel <- renderUI({
      id <- selected_node()
      if (is.null(id)) return(p(class = "text-muted",
        "Click a node for details. Double-click to show only its neighbourhood."))
      fields <- node_details(id, tables, projects_eff())
      if (is.null(fields)) return(p("No details for ", code(id)))

      g <- filtered_graph()
      links <- dplyr::filter(g$edges, from == id | to == id) |>
        dplyr::mutate(other = ifelse(from == id, to, from)) |>
        dplyr::left_join(dplyr::select(g$nodes, id, label), by = c("other" = "id"))

      # Q2: for a company, also list everything it reaches us through.
      reach <- if (startsWith(id, "comp:")) company_reach(g, id)

      tagList(
        h5(sub("^[a-z]+:", "", id)),
        tags$dl(purrr::imap(fields, \(v, k) tagList(tags$dt(k), tags$dd(v)))),
        if (!is.null(reach)) tagList(
          h6("Connected to us through"),
          tags$dl(purrr::imap(reach, \(v, k) tagList(tags$dt(k), tags$dd(paste(v, collapse = ", ")))))
        ),
        h6(sprintf("Connections (%d)", nrow(links))),
        tags$ul(purrr::pmap(links, \(type, label, attr, ...) {
          tags$li(tags$b(label), " – ", type, if (!is.na(attr)) paste0(" (", attr, ")"))
        }))
      )
    })

    # ---- Q9: shortest path ----------------------------------------------------
    # ignoreNULL = FALSE: the default pair is shown as soon as the tab opens, so the
    # view is never empty; Find path recomputes for the chosen pair.
    shortest_path <- eventReactive(input$find_path, {
      req(input$person_a, input$person_b)
      g <- build_graph(tables, projects_eff())
      shortest_path_steps(g, input$person_a, input$person_b, input$path_mode)
    }, ignoreNULL = FALSE)

    output$path_title <- renderUI({
      r <- shortest_path()
      if (input$person_a == input$person_b) return(action_title("Pick two different people."))
      if (!r$found) return(action_title("No path found with this definition."))
      action_title(sprintf("%s reaches %s in %d steps (cost %s)", r$steps$from[1], r$steps$to[nrow(r$steps)],
                           nrow(r$steps), format(r$cost)))
    })

    # Q9
    output$path_steps <- renderUI({
      r <- shortest_path()
      req(r$found)
      tags$ol(purrr::pmap(r$steps, \(from, relation, to, ...) {
        tags$li(class = "mb-1", tags$b(from), " \u2192 ", tags$span(class = "text-muted", relation_text(relation)),
                " \u2192 ", tags$b(to))
      }))
    })

    output$path_network <- visNetwork::renderVisNetwork({
      r <- shortest_path()
      validate(need(r$found, "No path to draw."))
      g <- build_graph(tables, projects_eff())
      nodes <- style_nodes(dplyr::filter(g$nodes, id %in% r$nodes), projects_eff(),
                           communities = NULL)
      edges <- dplyr::tibble(from = r$nodes[-length(r$nodes)], to = r$nodes[-1])
      visNetwork::visNetwork(nodes, edges) |>
        visNetwork::visHierarchicalLayout(direction = "LR", sortMethod = "directed") |>
        visNetwork::visEdges(color = ACCENT_COLOUR, width = 3) |>
        visNetwork::visNodes(font = list(size = 18)) |>
        visNetwork::visInteraction(dragNodes = FALSE)
    })

    # ---- Q7: what if a project ends -------------------------------------------
    # A project selected elsewhere becomes the one to simulate.
    observe({
      id <- selected_node()
      req(id, startsWith(id, "proj:"))
      acr <- sub("^proj:", "", id)
      req(acr %in% tables$project$acronym[tables$project$status != "rejected"])
      updateSelectInput(session, "sim_project", selected = acr)
    })
    # The end date starts at the project's planned end.
    observeEvent(input$sim_project, {
      end <- tables$project$end_date[tables$project$acronym == input$sim_project]
      updateDateInput(session, "sim_end", value = if (is.na(end)) ref_date() else end)
    })

    # Runs once on opening (ignoreNULL = FALSE) for the first project at its planned
    # end, so the view is never empty; Simulate recomputes for the chosen date.
    sim_result <- eventReactive(input$simulate, {
      req(input$sim_project)
      end <- if (input$simulate == 0) {
        planned <- tables$project$end_date[tables$project$acronym == input$sim_project]
        if (is.na(planned)) ref_date() else planned
      } else input$sim_end
      simulate_project_end(tables, input$sim_project, end, ref_date())
    }, ignoreNULL = FALSE)

    output$sim_title <- renderUI({
      r <- sim_result()
      lost <- r$companies$company[r$companies$outcome == "no link left"]
      pipe <- r$companies$company[r$companies$outcome == "pipeline only"]
      action_title(if (length(lost) == 0 && length(pipe) == 0) "Every partner keeps a running project."
         else paste0(
           if (length(lost)) paste0("No link left with: ", paste(lost, collapse = ", "), ". ") else "",
           if (length(pipe)) paste0("Only a pipeline link with: ", paste(pipe, collapse = ", "), ".") else ""))
    })

    # Q7: the project, its contacts and companies, coloured by what is left.
    output$sim_network <- visNetwork::renderVisNetwork({
      r <- sim_result()
      validate(need(nrow(r$contacts) > 0, "This project has no external contacts."))
      proj_id <- paste0("proj:", isolate(input$sim_project))
      nodes <- dplyr::bind_rows(
        dplyr::tibble(id = proj_id, label = isolate(input$sim_project), shape = "square",
                      color = status_colour(r$project_after), size = 26),
        r$contacts |> dplyr::transmute(id = paste0("con:", id), label = contact, shape = "dot",
                                       color = unname(OUTCOME_COLOURS[outcome]), size = 16),
        r$companies |> dplyr::transmute(id = paste0("comp:", company), label = company, shape = "star",
                                        color = unname(OUTCOME_COLOURS[outcome]), size = 22)
      )
      edges <- dplyr::bind_rows(
        dplyr::tibble(from = paste0("con:", r$contacts$id), to = proj_id),
        dplyr::tibble(from = paste0("con:", r$contacts$id), to = paste0("comp:", r$contacts$company))
      )
      visNetwork::visNetwork(nodes, edges) |>
        visNetwork::visIgraphLayout(layout = "layout_with_fr", randomSeed = 42) |>
        visNetwork::visEdges(color = "#D0D0D0")
    })

    output$sim_table <- DT::renderDT({
      r <- sim_result()
      r$contacts |>
        dplyr::transmute(Contact = contact, Company = company, `Other running` = other_running,
                         `In pipeline` = other_pipeline, Outcome = outcome) |>
        DT::datatable(rownames = FALSE, selection = "none", options = list(dom = "t", paging = FALSE))
    })
  })
}
