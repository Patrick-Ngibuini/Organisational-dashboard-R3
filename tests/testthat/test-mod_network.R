library(shiny)
library(bslib)
source(here::here("R", "mod_network.R"))

con <- new_db()
tables <- read_all(con)
DBI::dbDisconnect(con)
pe <- projects_eff(tables$project, tables$funds_group, as.Date("2026-10-18"))

# The app's default sidebar: every group, every status but rejected, the full period.
period <- range(c(tables$project$start_date, tables$project$end_date), na.rm = TRUE)
fg <- build_graph(tables, pe) |>
  filter_graph(pe, hide_rejected = FALSE, status_filter = setdiff(STATUSES, "rejected"),
               period = period, group = tables$research_group$abbreviation)

kesselberg_contacts <- tables$works_at$external_contact[tables$works_at$company == "Stad Kesselberg"]
labels_of <- \(nodes, t) sort(nodes$label[nodes$type == t])

# Q2 acceptance criterion (docs/Asking_right_questions.pdf).
test_that("Q2: double-clicking Stad Kesselberg shows its departments, contacts, projects and groups", {
  for (view in c("Partners", "Everything")) {
    testServer(
      mod_network_server,
      args = list(tables = tables, projects_eff = reactive(pe), filtered_graph = reactive(fg),
                  selected_node = reactiveVal(NULL), ref_date = reactive(as.Date("2026-10-18"))),
      {
        session$setInputs(view = view, network_dblclick = "comp:Stad Kesselberg")
        n <- ego_graph_r()$nodes
        expect_equal(labels_of(n, "company"), "Stad Kesselberg")
        expect_equal(labels_of(n, "department"), c("Smart City Office", "Welfare Services"))
        expect_setequal(n$id[n$type == "contact"], paste0("con:", kesselberg_contacts))
        expect_length(kesselberg_contacts, 4)
        expect_equal(labels_of(n, "project"), c("CITYPULSE", "DOCMINE", "SENIORLINK"))
        expect_equal(labels_of(n, "group"), c("DSAI", "HCD"))
        # Only that chain: no colleagues, skills or other companies.
        expect_setequal(unique(n$type), c("company", "department", "contact", "project", "group"))

        panel <- as.character(output$ego_panel$html)
        expect_match(panel, "Connected to us through")
        for (x in c("Smart City Office", "Welfare Services", "CITYPULSE", "DOCMINE", "SENIORLINK",
                    "DSAI", "HCD")) expect_match(panel, x, fixed = TRUE)
      }
    )
  }
})

test_that("double-clicking a project still shows only its direct neighbours", {
  testServer(
    mod_network_server,
    args = list(tables = tables, projects_eff = reactive(pe), filtered_graph = reactive(fg),
                selected_node = reactiveVal(NULL), ref_date = reactive(as.Date("2026-10-18"))),
    {
      session$setInputs(view = "Partners", network_dblclick = "proj:CITYPULSE")
      e <- ego_graph_r()$edges
      expect_true(all(e$from == "proj:CITYPULSE" | e$to == "proj:CITYPULSE"))
    }
  )
})
