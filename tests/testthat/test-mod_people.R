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
      expect_match(as.character(output$skill_list$html), "only ")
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

test_that("the free staff view answers Q8 for the groups in the sidebar", {
  ref <- as.Date("2025-09-01")
  pe <- projects_eff(tables$project, tables$funds_group, ref)
  grp <- reactiveVal("SET")
  testServer(
    mod_people_server,
    args = list(tables = tables, projects_eff = reactive(pe), selected_node = reactiveVal(NULL),
                group = grp, ref_date = reactive(ref)),
    {
      session$setInputs(leaver = "bram.wouters@example.org", months = 6)
      title <- \() as.character(output$free_title$html)
      expect_match(title(), "By 2026-03-01, 8 of 8 SET staff will have no running project")
      expect_equal(nrow(free_staff()), 8)
      expect_true(nchar(output$free_chart) > 0)
      expect_true(nchar(output$free_staff) > 0)
      session$setInputs(months = 5)
      expect_match(title(), "4 of 8 SET staff")
      grp(c("DSAI", "HCD", "SET"))
      session$flushReact()
      expect_match(title(), "of 19 staff")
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
      expect_equal(nrow(skill_split()), 16)
      expect_match(as.character(output$heat_title$html), "4 of 16 skills are in use")
      expect_true(nchar(output$skill_use_chart) > 0)
      session$setInputs(category = "energy")
      expect_true(all(skill_use()$skill %in% tables$skill$name[tables$skill$category == "energy"]))
    }
  )
})

test_that("Q10 view follows the reference date, category and sidebar groups", {
  earlier <- projects_eff(tables$project, tables$funds_group, as.Date("2025-06-01"))
  groups <- reactiveVal(c("DSAI", "HCD", "SET"))
  testServer(
    mod_people_server,
    args = list(tables = tables, projects_eff = reactive(earlier), selected_node = reactiveVal(NULL),
                group = groups, ref_date = reactive(as.Date("2025-06-01"))),
    {
      session$setInputs(leaver = "bram.wouters@example.org", category = "energy",
                        max_holders = 1, min_level = "expert")
      expect_equal(unique(skill_use()$skill), c("Building physics", "Energy monitoring"))
      expect_match(as.character(output$heat_title$html), "2 of 2 energy skills are in use")
      expect_true(nchar(output$skill_use_chart) > 0)
      groups("HCD")
      session$flushReact()
      expect_equal(nrow(skill_split()), 0)
      expect_error(output$skill_use_chart, "Nobody in the selected research groups")
    }
  )
})

test_that("skill gaps read as what a stand-in would need to learn", {
  expect_equal(learn_text("Explainable AI (none vs expert), Python (basic vs advanced)"),
               "Explainable AI (expert), Python (basic \u2192 advanced)")
})

test_that("skills-in-use hover names the group of each bar, not the last group", {
  # At this reference date only SENIORLINK runs, and its team is all HCD.
  testServer(
    mod_people_server,
    args = list(tables = tables, projects_eff = reactive(pe), selected_node = reactiveVal(NULL),
                group = reactive(c("DSAI", "HCD", "SET")), ref_date = reactive(ref)),
    {
      session$setInputs(leaver = "bram.wouters@example.org", category = "All",
                        max_holders = 1, min_level = "expert")
      chart <- output$skill_use_chart
      expect_match(chart, "Prototyping.{0,20} · HCD")
      expect_no_match(chart, "Prototyping.{0,20} · SET")
    }
  )
})
