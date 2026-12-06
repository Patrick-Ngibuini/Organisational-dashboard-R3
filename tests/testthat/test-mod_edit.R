library(shiny)
library(bslib)
source(here::here("R", "mod_edit.R"))

edit_tables <- local({
  con <- new_db()
  on.exit(DBI::dbDisconnect(con))
  read_all(con)
})

project_fields <- function(con, acronym) {
  p <- read_projects(con)
  as.list(p[p$acronym == acronym, ])
}
no_funding <- dplyr::tibble(research_group = character(), budget = numeric())
no_team <- dplyr::tibble(employee = character(), role = character())

test_that("save_project changes a project, its funding and its team", {
  con <- new_db()
  on.exit(DBI::dbDisconnect(con))
  DBI::dbExecute(con, "UPDATE works_on SET fte_percentage = 40
                       WHERE project = 'CITYPULSE' AND employee = 'karen.smets@example.org'")
  p <- project_fields(con, "CITYPULSE")
  p$title <- "New title"
  p$end_date <- as.Date("2026-12-31")
  save_project(con, p,
               funding = dplyr::tibble(research_group = c("DSAI", "HCD", "SET"), budget = c(200000, NA, 0)),
               team = dplyr::tibble(employee = c("femke.jacobs@example.org", "karen.smets@example.org"),
                                    role = c("responsible", "support")))
  t <- read_all(con)
  saved <- t$project[t$project$acronym == "CITYPULSE", ]
  expect_equal(saved$title, "New title")
  expect_equal(saved$end_date, as.Date("2026-12-31"))
  expect_equal(saved$start_date, as.Date("2024-02-01"))  # unchanged
  fund <- t$funds_group[t$funds_group$project == "CITYPULSE", ]
  expect_equal(fund$research_group, "DSAI")  # empty and zero budgets are dropped
  expect_equal(fund$budget, 200000)
  team <- t$works_on[t$works_on$project == "CITYPULSE", ]
  expect_setequal(team$employee, c("femke.jacobs@example.org", "karen.smets@example.org"))
  expect_equal(team$role[team$employee == "karen.smets@example.org"], "support")
  expect_equal(team$fte_percentage[team$employee == "karen.smets@example.org"], 40)  # kept
  expect_equal(sum(t$participates_in$project == "CITYPULSE"), 3)  # contacts untouched
})

test_that("save_project adds a project and refuses a duplicate acronym", {
  con <- new_db()
  on.exit(DBI::dbDisconnect(con))
  p <- list(acronym = " SMARTGRID ", title = "Smart grid pilot", description = "", funding_programme = "VLAIO TETRA",
            status = "submitted", application_date = as.Date("2026-11-01"), approval_date = NA,
            start_date = as.Date("2027-03-01"), end_date = as.Date("2029-02-28"))
  save_project(con, p, dplyr::tibble(research_group = "SET", budget = 150000),
               dplyr::tibble(employee = "karen.smets@example.org", role = "responsible"), new = TRUE)
  saved <- project_fields(con, "SMARTGRID")  # acronym trimmed
  expect_equal(saved$title, "Smart grid pilot")
  expect_true(is.na(saved$description))  # empty text is stored as missing
  expect_true(is.na(saved$approval_date))
  expect_error(save_project(con, p, no_funding, no_team, new = TRUE), "already exists")
})

test_that("save_project refuses a broken project and changes nothing", {
  con <- new_db()
  on.exit(DBI::dbDisconnect(con))
  before <- read_all(con)
  p <- project_fields(con, "CITYPULSE")

  expect_error(save_project(con, modifyList(p, list(title = " ")), no_funding, no_team), "title is empty")
  expect_error(save_project(con, modifyList(p, list(acronym = "NOPE")), no_funding, no_team), "No project called NOPE")
  two_resp <- dplyr::tibble(employee = c("femke.jacobs@example.org", "karen.smets@example.org"),
                            role = "responsible")
  expect_error(save_project(con, p, no_funding, two_resp), "at most one responsible")
  twice <- dplyr::tibble(employee = "karen.smets@example.org", role = c("researcher", "support"))
  expect_error(save_project(con, p, no_funding, twice), "in the team twice")
  # Caught by validate_data() inside the transaction, after the funding and team were replaced.
  backwards <- modifyList(p, list(end_date = as.Date("2023-01-01")))
  expect_error(save_project(con, backwards, no_funding, no_team), "is not after start_date")

  expect_equal(read_all(con), before)
})

test_that("delete_project removes the project and its edges", {
  con <- new_db()
  on.exit(DBI::dbDisconnect(con))
  delete_project(con, "CITYPULSE")
  t <- read_all(con)
  expect_false("CITYPULSE" %in% t$project$acronym)
  expect_false("CITYPULSE" %in% c(t$funds_group$project, t$works_on$project, t$participates_in$project))
  expect_error(delete_project(con, "CITYPULSE"), "No project")
})

edit_server_args <- function(db, changes) {
  list(tables = edit_tables, db_path = db, on_change = \(edit = NULL) changes(c(changes(), list(edit))),
       selected_node = reactiveVal(NULL), nav_request = reactiveVal(NULL))
}
read_db <- function(db) {
  con <- db_connect(db)
  on.exit(DBI::dbDisconnect(con))
  read_all(con)
}
# The form's inputs for a project as stored, as the browser would send them.
form_inputs <- function(acronym) {
  p <- edit_tables$project[edit_tables$project$acronym == acronym, ]
  fund <- edit_tables$funds_group[edit_tables$funds_group$project == acronym, ]
  team <- edit_tables$works_on[edit_tables$works_on$project == acronym, ]
  budget <- \(g) if (g %in% fund$research_group) fund$budget[fund$research_group == g] else NA
  list(title = p$title, description = p$description, programme = p$funding_programme, status = p$status,
       application_date = p$application_date, approval_date = p$approval_date,
       start_date = p$start_date, end_date = p$end_date,
       budget_DSAI = budget("DSAI"), budget_HCD = budget("HCD"), budget_SET = budget("SET"),
       responsible = team$employee[team$role == "responsible"],
       researchers = team$employee[team$role == "researcher"],
       support = team$employee[team$role == "support"])
}

test_that("Edit project saves a change and reloads on the project", {
  db <- seeded_file_db()
  changes <- reactiveVal(list())
  testServer(mod_edit_server, args = edit_server_args(db, changes), {
    session$setInputs(project = "CITYPULSE")
    expect_equal(current()$project$title, edit_tables$project$title[edit_tables$project$acronym == "CITYPULSE"])
    do.call(session$setInputs, modifyList(form_inputs("CITYPULSE"), list(status = "finished", budget_SET = 25000)))
    session$setInputs(save = 1)
    expect_null(save_error())
    expect_equal(changes(), list("CITYPULSE"))
  })
  t <- read_db(db)
  expect_equal(t$project$status[t$project$acronym == "CITYPULSE"], "finished")
  fund <- t$funds_group[t$funds_group$project == "CITYPULSE", ]
  expect_equal(fund$budget[fund$research_group == "SET"], 25000)
  expect_equal(sum(t$works_on$project == "CITYPULSE"), 3)  # team as it was
})

test_that("Edit project shows why a change was refused and does not reload", {
  db <- seeded_file_db()
  changes <- reactiveVal(list())
  testServer(mod_edit_server, args = edit_server_args(db, changes), {
    session$setInputs(project = "CITYPULSE")
    do.call(session$setInputs, modifyList(form_inputs("CITYPULSE"), list(end_date = as.Date("2020-01-01"))))
    session$setInputs(save = 1)
    expect_match(save_error(), "is not after start_date")
    expect_match(as.character(output$message$html), "nothing has changed")
    expect_length(changes(), 0)
    session$setInputs(project = "XAICARE")  # another project clears the message
    expect_null(save_error())
  })
  expect_equal(read_db(db)$project, edit_tables$project)
})

test_that("Edit project adds a new project", {
  db <- seeded_file_db()
  changes <- reactiveVal(list())
  testServer(mod_edit_server, args = edit_server_args(db, changes), {
    session$setInputs(project = NEW_PROJECT)
    expect_equal(current()$project$status, "draft")
    session$setInputs(acronym = "SMARTGRID", title = "Smart grid pilot", description = "", programme = "",
                      status = "draft", application_date = NULL, approval_date = NULL,
                      start_date = NULL, end_date = NULL, budget_DSAI = NA, budget_HCD = NA, budget_SET = 50000,
                      responsible = "", researchers = "karen.smets@example.org", support = NULL)
    session$setInputs(save = 1)
    expect_null(save_error())
    expect_equal(changes(), list("SMARTGRID"))
  })
  t <- read_db(db)
  expect_true("SMARTGRID" %in% t$project$acronym)
  expect_equal(t$works_on$role[t$works_on$project == "SMARTGRID"], "researcher")
})

test_that("Edit project deletes after confirmation", {
  db <- seeded_file_db()
  changes <- reactiveVal(list())
  testServer(mod_edit_server, args = edit_server_args(db, changes), {
    session$setInputs(project = "CITYPULSE")
    session$setInputs(delete = 1)
    expect_true("CITYPULSE" %in% read_db(db)$project$acronym)  # nothing deleted before confirming
    session$setInputs(confirm_delete = 1)
    expect_equal(changes(), list(NULL))
  })
  expect_false("CITYPULSE" %in% read_db(db)$project$acronym)
})

test_that("Edit project opens the project selected elsewhere or requested", {
  sel <- reactiveVal(NULL)
  req_nav <- reactiveVal(NULL)
  testServer(mod_edit_server,
             args = list(tables = edit_tables, db_path = seeded_file_db(), on_change = \(edit = NULL) NULL,
                         selected_node = sel, nav_request = req_nav), {
    expect_equal(wanted(), sort(edit_tables$project$acronym)[1])
    sel("proj:XAICARE")
    session$flushReact()
    expect_equal(wanted(), "XAICARE")
    sel("emp:karen.smets@example.org")  # not a project: nothing changes
    session$flushReact()
    expect_equal(wanted(), "XAICARE")
    req_nav(list(tab = "Projects", edit = "CITYPULSE"))
    session$flushReact()
    expect_equal(wanted(), "CITYPULSE")
  })
})
