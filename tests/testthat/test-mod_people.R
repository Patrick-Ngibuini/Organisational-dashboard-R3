library(shiny)
library(bslib)
source(here::here("R", "mod_people.R"))

con <- new_db()
tables <- read_all(con)
DBI::dbDisconnect(con)
ref <- as.Date("2026-11-29")
pe <- projects_eff(tables$project, tables$funds_group, ref)

test_that("people outputs render and a click makes the leaver the shared selection", {
  sel <- reactiveVal(NULL)
  testServer(
    mod_people_server,
    args = list(tables = tables, projects_eff = reactive(pe), selected_node = sel,
                group = reactive(c("DSAI", "HCD", "SET")), ref_date = reactive(ref)),
    {
      session$setInputs(leaver = "bram.wouters@example.org", category = "ML", max_holders = 1,
                        min_level = "expert")
      expect_match(as.character(output$leave_headline$html), "Bram Wouters leaves")
      expect_equal(nrow(skill_coverage()), 2)
      expect_true(nchar(output$skill_matrix) > 0)
      session$setInputs(arc_click = "femke.jacobs@example.org")
      expect_equal(sel(), "emp:femke.jacobs@example.org")
    }
  )
})

test_that("the rare skills title counts skills and holders in plain English", {
  testServer(
    mod_people_server,
    args = list(tables = tables, projects_eff = reactive(pe), selected_node = reactiveVal(NULL),
                group = reactive(c("DSAI", "HCD", "SET")), ref_date = reactive(ref)),
    {
      title <- \() as.character(output$skill_title$html)
      session$setInputs(leaver = "bram.wouters@example.org", category = "ML", max_holders = 1,
                        min_level = "expert")
      expect_match(title(), "2 skills rest on a single person")
      # design: Service design has 2 holders, Prototyping 3, User research 6
      session$setInputs(category = "design")
      expect_match(title(), "No skill rests on a single person")
      session$setInputs(max_holders = 2)
      expect_match(title(), "1 skill rests on at most 2 people")
    }
  )
})

test_that("skills in use share the category filter with rare skills", {
  testServer(
    mod_people_server,
    args = list(tables = tables, projects_eff = reactive(pe), selected_node = reactiveVal(NULL),
                group = reactive(c("DSAI", "HCD", "SET")), ref_date = reactive(ref)),
    {
      session$setInputs(leaver = "bram.wouters@example.org", category = "All",
                        max_holders = 1, min_level = "expert")
      expect_gt(nrow(skill_use()), 0)
      expect_true(nchar(output$skill_heatmap) > 0)
      session$setInputs(category = "energy")
      expect_true(all(skill_use()$skill %in% tables$skill$name[tables$skill$category == "energy"]))
    }
  )
})
