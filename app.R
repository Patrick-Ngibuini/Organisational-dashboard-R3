# R3 ReE Research Network: entry point of the Shiny app.
# Loads the data once (builds db/app.sqlite from data/seed.json on the first start),
# builds the page (navbar, sidebar filters) and wires the tab modules in R/mod_*.R.
# Start with shiny::runApp() or docker compose up; see README.

library(shiny)
library(bslib)
library(dplyr)
library(tidyr)
library(purrr)
library(lubridate)
library(visNetwork)

for (f in list.files(here::here("R"), pattern = "\\.R$", full.names = TRUE)) source(f)

# Load data once, outside `server`. On the first start the SQLite database is
# built from data/seed.json, which is not in the repository (see README, "Data").
# Import (R/mod_data.R) and Apply on the Status check (R/mod_projects.R) change
# the database and call load_app_data() again; `ui` is a function so every page
# load builds its choices from the current data.
db_path <- here::here("db", "app.sqlite")
seed_path <- here::here("data", "seed.json")

load_app_data <- function() {
  con <- db_connect(db_path)
  on.exit(DBI::dbDisconnect(con))
  if (!db_has_data(con)) {
    if (!file.exists(seed_path)) {
      stop("data/seed.json is missing. Copy the course dataset (seed.json) into the ",
           "data/ folder and start the app again. See README, section 'Data'.", call. = FALSE)
    }
    import_seed(con, seed_path)
  }
  tables <- read_all(con)
  active_staff <- tables$employee |> filter(active) |> arrange(last_name)
  list(
    tables = tables,
    period_default = range(c(tables$project$start_date, tables$project$end_date), na.rm = TRUE),
    group_choices = tables$research_group$abbreviation,
    programmes = sort(unique(na.omit(tables$project$funding_programme))),
    project_choices = sort(tables$project$acronym[tables$project$status != "rejected"]),
    skill_categories = sort(unique(na.omit(tables$skill$category))),
    path_choices = path_people(tables),
    people_choices = setNames(active_staff$email, paste(active_staff$first_name, active_staff$last_name)),
    kpi_years = tables$project |>
      transmute(year = year(coalesce(start_date, application_date))) |>
      pull(year) |> range(na.rm = TRUE)
  )
}
app_data <- load_app_data()

# The reactive in `server` is called projects_eff (as in the diagram) and would
# shadow the function of the same name, so keep a handle on the function.
compute_projects_eff <- projects_eff

ui <- function(request) with(app_data, page_navbar(
  title = tagList(bsicons::bs_icon("diagram-3-fill"), "R3 ReE Research Network"),
  window_title = "R3 ReE Research Network",
  id = "main_tab",
  fillable = c("Network", "Projects", "People"),  # Start and Overview scroll instead of squeezing
  theme = app_theme(),
  sidebar = sidebar(
    width = 260,
    dateInput("ref_date", "Reference date", value = Sys.Date()),
    # Only the filters that act on the current tab are shown.
    conditionalPanel(
      "input.main_tab != 'Start'",
      selectInput("group", "Research group", choices = group_choices,
                  selected = group_choices, multiple = TRUE)
    ),
    # Overview uses status and period only for the key contacts (Q1); its KPIs
    # and charts follow the year slider on the tab itself.
    conditionalPanel(
      "input.main_tab == 'Network' || input.main_tab == 'Projects' || input.main_tab == 'Overview'",
      conditionalPanel(
        "input.main_tab == 'Overview'",
        p(class = "text-muted small mb-2",
          "On Overview, project status and period only decide which projects count for the key contacts.")
      ),
      checkboxGroupInput("status_filter", "Project status", choices = STATUSES,
                         selected = setdiff(STATUSES, "rejected")),
      dateRangeInput("period", "Period", start = period_default[1], end = period_default[2])
    )
  ),
  # The app opens on the three questions it was built for; the other tabs go deeper.
  nav_panel(tagList(bsicons::bs_icon("chat-square-text"), "Start"), value = "Start", mod_start_ui("start")),
  nav_panel(tagList(bsicons::bs_icon("speedometer2"), "Overview"), value = "Overview", mod_kpis_ui("kpis", kpi_years)),
  nav_panel(tagList(bsicons::bs_icon("share"), "Network"), value = "Network", mod_network_ui("network", project_choices, path_choices)),
  nav_panel(tagList(bsicons::bs_icon("kanban"), "Projects"), value = "Projects", mod_projects_ui("projects", programmes)),
  nav_panel(tagList(bsicons::bs_icon("people"), "People"), value = "People", mod_people_ui("people", skill_categories, people_choices)),
  nav_spacer(),
  nav_item(mod_data_ui("data"))
))

server <- function(input, output, session) {
  tables <- app_data$tables

  # After an import, a status correction or a project edit: read the database
  # again and reload the page with it. `edit` reopens Projects > Edit project on
  # that project after the reload (through ?edit= in the address).
  reload_data <- function(edit = NULL) {
    app_data <<- load_app_data()
    if (!is.null(edit)) updateQueryString(paste0("?edit=", utils::URLencode(edit, reserved = TRUE)), mode = "replace")
    session$reload()
  }
  mod_data_server("data", db_path, on_import = reload_data)

  projects_eff <- reactive({
    req(input$ref_date)
    compute_projects_eff(tables$project, tables$funds_group, input$ref_date)
  })

  # Rejected projects are hidden by leaving "rejected" unticked in status_filter.
  filtered_graph <- reactive({
    build_graph(tables, projects_eff()) |>
      filter_graph(projects_eff(), hide_rejected = FALSE, status_filter = input$status_filter,
                   period = input$period, group = input$group %||% character())
  })

  # Written by observers only (node clicks, table row selections).
  selected_node <- reactiveVal(NULL)
  # Plain handles on inputs, so modules get reactives instead of reading input.
  group <- reactive(input$group)
  period <- reactive(input$period)
  status_filter <- reactive(input$status_filter)
  ref_date <- reactive(input$ref_date)

  # A button on one tab can ask to show something on another (e.g. "Show energy
  # partners" on Start). app.R switches the tab and sidebar; the Network module
  # sets its own view and focus node from the same request.
  nav_request <- reactiveVal(NULL)
  observeEvent(nav_request(), {
    r <- nav_request()
    if (!is.null(r$group)) updateSelectInput(session, "group", selected = r$group)
    nav_select("main_tab", r$tab)
  })

  # ?edit=ACRONYM (set by reload_data()) opens that project in Edit project once;
  # the parameter is then dropped so a manual reload starts normally.
  observe({
    edit <- parseQueryString(session$clientData$url_search %||% "")$edit
    if (!is.null(edit)) {
      updateQueryString("?", mode = "replace")
      nav_request(list(tab = "Projects", edit = edit))
    }
  }) |> bindEvent(session$clientData$url_search, once = TRUE)

  mod_start_server("start", tables, projects_eff, selected_node, nav_request)
  mod_kpis_server("kpis", tables, projects_eff, filtered_graph, group, ref_date, selected_node, nav_request)
  mod_network_server("network", tables, projects_eff, filtered_graph, selected_node, ref_date, nav_request)
  mod_projects_server("projects", tables, projects_eff, selected_node, group, period, status_filter, ref_date,
                      db_path = db_path, on_change = reload_data, nav_request = nav_request)
  mod_people_server("people", tables, projects_eff, selected_node, group, ref_date)
}

shinyApp(ui, server)
