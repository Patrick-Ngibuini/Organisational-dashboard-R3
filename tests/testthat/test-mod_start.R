library(shiny)
library(bslib)
source(here::here("R", "mod_start.R"))

con <- new_db()
tables <- read_all(con)
DBI::dbDisconnect(con)
pe <- projects_eff(tables$project, tables$funds_group, as.Date("2026-12-08"))

test_that("question 3 fills the search and finds the explainable-AI expert", {
  sel <- reactiveVal(NULL)
  testServer(
    mod_start_server,
    args = list(tables = tables, projects_eff = reactive(pe), selected_node = sel,
                nav_request = reactiveVal(NULL)),
    {
      session$setInputs(query = "explainable AI in healthcare")
      session$elapse(500)  # the search waits for a pause in typing
      expect_equal(result()$people$name[1], "Bram Wouters")
      expect_match(as.character(output$result_title$html), "Ask Bram Wouters first")
      expect_match(as.character(output$projects$html), "XAICARE")
      session$setInputs(people_rows_selected = 1)
      expect_equal(sel(), "emp:bram.wouters@example.org")
    }
  )
})

test_that("question 2 asks for the network with the SET group and the partner view", {
  nav <- reactiveVal(NULL)
  testServer(
    mod_start_server,
    args = list(tables = tables, projects_eff = reactive(pe), selected_node = reactiveVal(NULL),
                nav_request = nav),
    {
      session$setInputs(ask_energy = 1)
      expect_equal(nav()$tab, "Network")
      expect_equal(nav()$group, "SET")
      expect_equal(nav()$view, "Partners")
    }
  )
})

test_that("an empty or unknown query explains itself instead of failing", {
  testServer(
    mod_start_server,
    args = list(tables = tables, projects_eff = reactive(pe), selected_node = reactiveVal(NULL),
                nav_request = reactiveVal(NULL)),
    {
      session$setInputs(query = "")
      session$elapse(500)
      expect_match(as.character(output$result_title$html), "Type a topic")
      session$setInputs(query = "zzz")
      session$elapse(500)
      expect_match(as.character(output$result_title$html), "Nobody")
    }
  )
})
