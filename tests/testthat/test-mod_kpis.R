library(shiny)
library(bslib)
source(here::here("R", "mod_kpis.R"))

con <- new_db()
tables <- read_all(con)
DBI::dbDisconnect(con)
ref <- as.Date("2026-11-29")
pe <- projects_eff(tables$project, tables$funds_group, ref)
kpi <- \(...) kpi_summary(pe, tables$funds_group, tables$participates_in, ...)

test_that("kpi_summary totals over all groups and years", {
  k <- kpi()$cards
  rejected <- pe$acronym[pe$status == "rejected"]
  expect_equal(k$budget, sum(tables$funds_group$budget[!tables$funds_group$project %in% rejected]))
  expect_equal(k$budget, 2045000)
  expect_equal(k$approved, 8)   # 5 running + 2 finished + 1 approved
  expect_equal(k$contacts, 15)  # every contact is on a non-rejected project
})

test_that("kpi_summary follows group and year range", {
  dsai <- kpi(group = "DSAI")
  funded <- tables$funds_group$project[tables$funds_group$research_group == "DSAI"]
  expect_setequal(dsai$projects$acronym, funded)
  expect_equal(unique(dsai$years$research_group), "DSAI")
  expect_equal(dsai$cards$budget, 1015000)

  yrs <- kpi(year_range = c(2024L, 2025L))
  expect_true(all(yrs$projects$year %in% 2024:2025))
  expect_equal(sort(unique(yrs$years$year)), 2024:2025)  # empty years are zero-filled

  none <- kpi(group = character())$cards
  expect_equal(none$budget, 0)
  expect_equal(none$approved, 0)
})

test_that("yearly budgets add up to the card budget, approvals to the approved count", {
  k <- kpi(year_range = c(2020L, 2026L))
  expect_equal(sum(k$years$budget), k$cards$budget)
  one_group <- kpi(group = "SET", year_range = c(2023L, 2025L))
  expect_equal(one_group$cards$budget, 530000)
  expect_equal(one_group$cards$approved, 2)
  expect_equal(one_group$cards$contacts, 5)
})

test_that("Q11 acceptance: SET in 2023-2025", {
  # docs/questions_Q9-Q11.md: EUR 530,000, 2 approved, 5 contacts; WARMWIJK in
  # 2023, SENSEHOME in 2024, nothing in 2025.
  k <- kpi(group = "SET", year_range = c(2023L, 2025L))
  expect_equal(unlist(k$cards), c(budget = 530000, approved = 2, contacts = 5))
  expect_equal(k$years$year, 2023:2025)
  expect_equal(k$years$budget, c(320000, 210000, 0))
  expect_equal(k$years$approved, c(2, 0, 0))
  expect_equal(k$projects$acronym, c("WARMWIJK", "SENSEHOME"))
})

test_that("overview outputs render and the report downloads", {
  testServer(
    mod_kpis_server,
    args = list(tables = tables, projects_eff = reactive(pe),
                filtered_graph = reactive(build_graph(tables, pe)),
                group = reactive(c("DSAI", "HCD", "SET")), ref_date = reactive(ref)),
    {
      session$setInputs(year_range = c(2020L, 2026L))
      expect_gt(nrow(key_contacts()), 0)
      expect_true(all(key_contacts()$projects >= 2))
      expect_true(nchar(output$contacts_table) > 0)
      expect_equal(kpis()$cards$approved, 8)
      expect_true(nchar(output$kpi_years) > 0)
      expect_true(nchar(output$kpi_approved) > 0)
      expect_match(as.character(output$headline$html), "On paper.*5.*projects are running. By their dates,.*1")
      expect_setequal(readxl::excel_sheets(output$download_report), c("KPIs", "Per year", "Projects"))
    }
  )
})

test_that("Q1: key contacts in at least N projects, selected and shown in the network", {
  sel <- reactiveVal(NULL)
  nav <- reactiveVal(NULL)
  testServer(
    mod_kpis_server,
    args = list(tables = tables, projects_eff = reactive(pe),
                filtered_graph = reactive(build_graph(tables, pe) |>
                                            filter_graph(pe, status_filter = setdiff(STATUSES, "rejected"))),
                group = reactive(c("DSAI", "HCD", "SET")), ref_date = reactive(ref),
                selected_node = sel, nav_request = nav),
    {
      session$setInputs(year_range = c(2020L, 2026L), min_projects = 3)
      expect_equal(key_contacts()$contact, "Anke Janssens")
      expect_equal(key_contacts()$company, "Stad Kesselberg")
      expect_match(key_contacts()$involvement, "CITYPULSE \\(.+\\), DOCMINE \\(.+\\), SENIORLINK \\(.+\\)")

      # Nothing selected yet: the button only explains.
      session$setInputs(show_contact = 1)
      expect_null(nav())

      session$setInputs(contacts_table_rows_selected = 1)
      expect_equal(sel(), key_contacts()$id[1])
      session$setInputs(show_contact = 2)
      expect_equal(nav()$tab, "Network")
      expect_equal(nav()$view, "Partners")
      expect_equal(nav()$centre, key_contacts()$id[1])

      session$setInputs(min_projects = 5)
      expect_equal(nrow(key_contacts()), 0)
      expect_null(selected_contact())
    }
  )
})
