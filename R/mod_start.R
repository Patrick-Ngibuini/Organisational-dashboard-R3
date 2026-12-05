# Start tab: the three questions from the brief, each one click from its answer,
# and "Find an expert" (expert_search() in R/search.R) for any other topic.
#
# Question 1 and 3 are answered here by the search; question 2 (energy partners)
# jumps to the Network tab with the right filter and view. Jumps go through
# `nav_request`, a reactiveVal that app.R (tab, sidebar) and the Network module
# (view, focus node) both listen to.

START_QUESTIONS <- list(
  list(id = "ask_topic", n = "1",
       text = "Who in our department has done something with forecasting, and which companies did we work with on it?",
       button = "Search “forecasting”"),
  list(id = "ask_energy", n = "2",
       text = "Which partners do we already know in the energy sector, and through which projects?",
       button = "Show energy partners"),
  list(id = "ask_xai", n = "3",
       text = "Who is the right colleague to ask about explainable AI in healthcare?",
       button = "Find the expert")
)

#' Start tab, UI
mod_start_ui <- function(id) {
  ns <- NS(id)
  question_card <- function(q) {
    div(class = "question-card",
        div(class = "question-num", q$n),
        p(class = "question-text", q$text),
        actionButton(ns(q$id), q$button, class = "btn-outline-primary btn-sm"))
  }
  tagList(
    div(class = "start-intro",
        h3("Every new call for proposals starts with the same questions."),
        p("Pick one, or search any topic below. Everything is answered from the department’s own records.")),
    do.call(layout_columns, c(list(col_widths = c(4, 4, 4), fill = FALSE),
                              lapply(START_QUESTIONS, question_card))),
    card(
      fill = FALSE,
      card_header(bsicons::bs_icon("search"), " Find an expert"),
      textInput(ns("query"), NULL, width = "100%",
                placeholder = "A topic, e.g. dashboards, NLP, heat pumps, explainable AI …"),
      uiOutput(ns("result_title")),
      layout_columns(
        col_widths = c(8, 4),
        div(DT::DTOutput(ns("people")), uiOutput(ns("show_person_ui"))),
        uiOutput(ns("projects"))
      )
    ),
    # What the answers are built from, so the page does not end in empty space.
    uiOutput(ns("data_strip"))
  )
}

#' Start tab, server
#' @param tables Named list of all node and edge tables, from [read_all()].
#' @param projects_eff Reactive: projects with effective status.
#' @param selected_node reactiveVal shared by all tabs; a row click writes it.
#' @param nav_request reactiveVal: `list(tab, group, view, centre, at)` asks the
#'   app to switch tab and the Network module to show a view or focus a node.
mod_start_server <- function(id, tables, projects_eff, selected_node, nav_request) {
  moduleServer(id, function(input, output, session) {
    all_groups <- tables$research_group$abbreviation

    # The dataset at a glance: what every answer in the app is built from.
    output$data_strip <- renderUI({
      n_links <- sum(vapply(tables[c("works_on", "member_of", "has_skill", "funds_group",
                                     "participates_in", "works_at")],
                            \(t) if (is.null(t)) 0L else nrow(t), integer(1)))
      stat <- \(n, what) div(class = "data-stat", div(class = "data-num", n), div(class = "data-lbl", what))
      div(class = "data-strip",
          h6(class = "section-label", "Built from the department's records"),
          div(class = "data-stats",
              stat(nrow(tables$employee), "colleagues"),
              stat(nrow(tables$research_group), "research groups"),
              stat(nrow(tables$project), "projects"),
              stat(nrow(tables$company), "partner companies"),
              stat(nrow(tables$external_contact), "external contacts"),
              stat(nrow(tables$skill), "skills"),
              stat(n_links, "links between them")))
    })

    # The question buttons: 1 and 3 fill in the search, 2 opens the network.
    observeEvent(input$ask_topic, updateTextInput(session, "query", value = "forecasting"))
    observeEvent(input$ask_xai, updateTextInput(session, "query", value = "explainable AI in healthcare"))
    observeEvent(input$ask_energy, {
      nav_request(list(tab = "Network", group = "SET", view = "Partners", centre = NULL, at = Sys.time()))
    })

    # A link like http://…/?q=dashboards opens the app with that search filled in.
    observe({
      q <- parseQueryString(session$clientData$url_search %||% "")$q
      if (!is.null(q)) updateTextInput(session, "query", value = q)
    }) |> bindEvent(session$clientData$url_search, once = TRUE)

    # Search while typing, but only after a short pause.
    query <- debounce(reactive(trimws(input$query %||% "")), 400)
    result <- reactive(expert_search(query(), tables, projects_eff()))

    # The "show in network" button only appears once there is someone to show.
    output$show_person_ui <- renderUI({
      req(nrow(result()$people) > 0)
      div(class = "pt-2", actionButton(session$ns("show_person"), "Show the selected person in the network",
                                       icon = bsicons::bs_icon("share"), class = "btn-sm"))
    })

    output$result_title <- renderUI({
      r <- result()
      if (length(r$terms) == 0) {
        return(p(class = "text-muted", "Type a topic, or pick one of the questions above."))
      }
      if (nrow(r$people) == 0) {
        return(action_title(sprintf("Nobody’s skills, bio or projects mention “%s”.", query())))
      }
      best <- r$people[1, ]
      action_title(sprintf("%d colleague%s know%s about “%s”. Ask %s first%s.",
                           nrow(r$people), if (nrow(r$people) == 1) "" else "s",
                           if (nrow(r$people) == 1) "s" else "", query(), best$name,
                           if (best$free) " (free now)" else ""))
    })

    output$people <- DT::renderDT({
      r <- result()
      req(nrow(r$people) > 0)
      r$people |>
        dplyr::transmute(Colleague = name, Group = group,
                         Matches = sprintf("%d of %d", covered, length(r$terms)),
                         Skills = skills, Projects = projects, `Partners on those projects` = partners,
                         `Free now` = ifelse(free, "yes", "no")) |>
        DT::datatable(selection = "single", rownames = FALSE, class = "compact",
                      options = list(dom = "t", paging = FALSE, ordering = FALSE, scrollX = TRUE))
    })

    # Clicking a person selects them everywhere (network, People tab).
    observeEvent(input$people_rows_selected, {
      selected_node(paste0("emp:", result()$people$email[input$people_rows_selected]))
    })

    observeEvent(input$show_person, {
      row <- input$people_rows_selected
      if (is.null(row)) {
        showNotification("Select a colleague in the table first.", type = "message")
        return()
      }
      centre <- paste0("emp:", result()$people$email[row])
      nav_request(list(tab = "Network", group = all_groups, view = "People and projects",
                       centre = centre, at = Sys.time()))
    })

    # Matching projects with their status and partners, then the partner list.
    output$projects <- renderUI({
      r <- result()
      req(nrow(r$projects) > 0)
      status_chip <- \(s) span(class = "status-chip", style = sprintf("background:%s", status_colour(s)), s)
      tagList(
        h6(class = "section-label", "Projects on this topic"),
        tags$ul(class = "list-unstyled", purrr::pmap(r$projects, \(acronym, title, eff_status, partners) {
          tags$li(class = "mb-2", tags$b(acronym), " ", status_chip(eff_status), br(),
                  span(class = "small", title),
                  if (nzchar(partners)) div(class = "small text-muted", "with ", partners))
        })),
        if (nrow(r$partners) > 0) tagList(
          h6(class = "section-label", "Companies we worked with on it"),
          tags$ul(class = "list-unstyled", purrr::pmap(r$partners, \(company, via) {
            tags$li(tags$b(company), span(class = "small text-muted", " via ", via))
          }))
        )
      )
    })
  })
}
