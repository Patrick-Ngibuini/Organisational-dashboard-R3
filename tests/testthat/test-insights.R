con <- new_db()
tables <- read_all(con)
DBI::dbDisconnect(con)
ref <- as.Date("2026-11-29")
pe <- projects_eff(tables$project, tables$funds_group, ref)
bram <- "bram.wouters@example.org"

test_that("skill vectors score levels 1 to 4 for active employees", {
  m <- skill_vectors(tables$has_skill, tables$employee)
  expect_equal(nrow(m), 19)  # one employee is inactive
  expect_false("sam.vranken@example.org" %in% rownames(m))
  expect_equal(unname(m[bram, "Explainable AI"]), 4)
  expect_equal(max(m), 4)
})

test_that("stand_ins ranks colleagues by weighted cosine similarity", {
  s <- stand_ins(bram, tables, pe)
  expect_false(bram %in% s$email)
  expect_equal(nrow(s), 18)
  expect_false(is.unsorted(rev(s$similarity)))
  expect_true(all(s$similarity >= 0 & s$similarity <= 1))
  expect_equal(s$name[1], "Femke Jacobs")
  expect_match(s$shared[1], "Data visualisation")
  expect_match(s$gaps[1], "Explainable AI")  # nobody else has it
  expect_equal(nrow(stand_ins("nobody@example.org", tables, pe)), 0)
})

test_that("similarity is symmetric", {
  a <- "an.claes@example.org"; b <- "femke.jacobs@example.org"
  sim <- \(x, y) stand_ins(x, tables, pe)$similarity[stand_ins(x, tables, pe)$email == y]
  expect_equal(sim(a, b), sim(b, a))
})

test_that("leave_impact lists lost skills, led projects and exposed contacts", {
  i <- leave_impact(bram, tables, pe)
  expect_equal(i$lost$skill, "Explainable AI")
  expect_setequal(i$led$project, c("AIAUDIT", "XAICARE"))
  expect_equal(i$led$open[i$led$project == "AIAUDIT"], TRUE)
  expect_equal(i$led$open[i$led$project == "XAICARE"], FALSE)  # finished by the reference date
  expect_equal(nrow(i$contacts), 2)
  expect_match(leave_headline("Bram Wouters", i), "1 skill disappears.*AIAUDIT")

  quiet <- leave_impact("quinten.dries@example.org", tables, pe)
  expect_match(leave_headline("Quinten Dries", quiet), "no skill|loses its lead|disappears", perl = TRUE)
})

test_that("rare_skills_table finds single-expert skills", {
  r <- rare_skills_table(tables, "ML", 1, "expert")
  expect_setequal(r$skill, c("Explainable AI", "Natural language processing"))
  expect_match(r$who[r$skill == "Explainable AI"], "Bram Wouters")
  expect_equal(nrow(rare_skills_table(tables, NULL, 1, "basic")), 4)
  expect_true(all(rare_skills_table(tables, NULL, 5, "basic")$holders <= 5))
})

test_that("key_contacts_table lists contacts in several projects with their roles", {
  g <- build_graph(tables, pe) |> filter_graph(pe, TRUE, STATUSES)
  k <- key_contacts_table(g, 3)
  expect_equal(k$contact, "Anke Janssens")
  expect_equal(k$projects, 3)
  expect_match(k$involvement, "CITYPULSE \\(funding_partner\\), DOCMINE \\(funding_partner\\), SENIORLINK \\(steering_committee\\)")
  expect_equal(k$id, "con:a.janssens@kesselberg.example")
  expect_gte(nrow(key_contacts_table(g, 1)), nrow(key_contacts_table(g, 2)))
})

test_that("free_staff_table follows planned end dates", {
  now <- free_staff_table(tables, pe, NULL, 1, ref)
  later <- free_staff_table(tables, pe, NULL, 6, ref)
  expect_gte(nrow(later), nrow(now))
  expect_true("Hanne Goossens" %in% later$name)          # leads SENIORLINK, ends 2027-03-31
  expect_false("Hanne Goossens" %in% now$name)
  expect_equal(unique(free_staff_table(tables, pe, "SET", 6, ref)$group), "SET")
  expect_equal(nrow(free_staff_table(tables, pe, character(), 6, ref)), 0)
})

test_that("simulate_project_end shows which partners lose their link", {
  r <- simulate_project_end(tables, "XAICARE", "2026-12-31", as.Date("2026-06-01"))
  expect_equal(r$project_after, "running")
  zorg <- r$companies[r$companies$company == "Zorgnet Hageland vzw", ]
  expect_equal(zorg$outcome, "no link left")
  vidt <- r$companies[grepl("Datatechnologie", r$companies$company), ]
  expect_equal(vidt$outcome, "pipeline only")  # only AIAUDIT (submitted) is left
  early <- simulate_project_end(tables, "XAICARE", "2026-07-01", as.Date("2026-09-01"))
  expect_equal(early$project_after, "finished")
})

test_that("partner_runway and headline_stats describe the pipeline", {
  p <- partner_runway(tables, pe, ref)
  expect_equal(nrow(p), 6)
  expect_equal(p$running[p$company == "Stad Kesselberg"], 1)
  expect_equal(p$months_since[p$company == "Stad Kesselberg"], 0)
  expect_equal(p$company[1], "Hageland Retail NV")  # coldest first
  h <- headline_stats(tables, pe)
  expect_equal(h[c("stored_running", "running", "mismatches", "projects", "staff")],
               list(stored_running = 5, running = 1, mismatches = 7, projects = 10, staff = 19))
  expect_equal(h$idle, 15)
})

test_that("collab_arcs links people on the same non-rejected project", {
  a <- collab_arcs(tables, pe)
  expect_equal(nrow(a$nodes), 19)
  expect_equal(a$nodes$index, 0:18)
  expect_true(all(c(a$links$source, a$links$target) %in% a$nodes$id))
  expect_true(all(a$links$source < a$links$target))
  expect_true(all(a$nodes$colour %in% GROUP_COLOURS))
})

test_that("status_check_table says what to correct", {
  s <- status_check_table(pe)
  expect_equal(s$correction[s$acronym == "WARMWIJK"], "set status to finished")
  expect_equal(nrow(s), 7)
  expect_match(s$correction[s$acronym == "AIAUDIT"], "approve or reject")
})

test_that("path_people lists active employees and contacts", {
  p <- path_people(tables)
  expect_equal(sum(startsWith(p, "emp:")), 19)
  expect_equal(sum(startsWith(p, "con:")), 15)
})

test_that("shortest_path_steps follows the chosen path definition", {
  g <- build_graph(tables, pe)
  an <- "emp:an.claes@example.org"; anke <- "con:a.janssens@kesselberg.example"

  fewest <- shortest_path_steps(g, an, anke, "fewest")
  expect_true(fewest$found)
  expect_equal(nrow(fewest$steps), 3)  # An -> DSAI -> CITYPULSE -> Anke
  expect_equal(fewest$nodes[c(1, length(fewest$nodes))], c(an, anke))

  via <- shortest_path_steps(g, an, anke, "projects")
  expect_equal(nrow(via$steps), 4)
  expect_true(all(grepl("^(works_on|participates_in)", via$steps$relation)))

  weighted <- shortest_path_steps(g, an, anke, "weighted")
  expect_equal(weighted$cost, 4)  # a shared project is cheaper than group + funding (2 + 2 + 1)
  expect_equal(weighted$nodes, via$nodes)

  expect_false(shortest_path_steps(g, an, an, "fewest")$found)
  expect_false(shortest_path_steps(g, an, "emp:nobody@example.org", "fewest")$found)
})

test_that("rejected projects are never used in a path", {
  g <- build_graph(tables, pe)
  r <- shortest_path_steps(g, "emp:an.claes@example.org", "con:a.janssens@kesselberg.example", "fewest")
  expect_false("SHELFVISION" %in% c(r$steps$from, r$steps$to))
})

test_that("skills_on_running counts people on running projects by skill and group", {
  now <- skills_on_running(tables, pe)
  running_team <- tables$works_on$employee[tables$works_on$project == "SENIORLINK"]
  team_skills <- as.character(tables$has_skill$skill[tables$has_skill$employee %in% running_team])
  expect_true(all(now$skill %in% team_skills))  # only SENIORLINK runs on 2026-11-29
  expect_true(all(now$people >= 1))
  earlier <- projects_eff(tables$project, tables$funds_group, as.Date("2025-06-01"))
  more <- skills_on_running(tables, earlier, "ML")
  expect_true(all(more$skill %in% tables$skill$name[tables$skill$category == "ML"]))
  expect_gt(nrow(skills_on_running(tables, earlier)), nrow(now))
})

test_that("suggest_collaborations only proposes pairs who never shared a project", {
  s <- suggest_collaborations(tables, pe)
  collab <- collab_pairs(tables, pe)
  expect_equal(nrow(dplyr::inner_join(s, collab, by = c("a", "b"))), 0)
  expect_false(is.unsorted(rev(s$score)))
  expect_true(all(s$score >= 0 & s$score <= 1))
  expect_gt(nrow(s), 100)
  set <- suggest_collaborations(tables, pe, "SET")
  groups <- primary_group_of(tables$member_of)
  set_people <- groups$employee[groups$group == "SET"]
  expect_true(all(set$a %in% set_people | set$b %in% set_people))
})

test_that("the backtest reports an AUC between 0 and 1 and beats chance", {
  b <- backtest_suggestions(tables, pe)
  expect_gt(b$positives, 0)
  expect_gt(b$negatives, 0)
  expect_gte(b$auc, 0)
  expect_lte(b$auc, 1)
  expect_gt(b$auc, 0.5)
  expect_true(is.na(backtest_suggestions(tables, pe, as.Date("2100-01-01"))$auc))
})

test_that("network_communities assigns every active person to a community", {
  c <- network_communities(tables, pe)
  expect_equal(nrow(c), 19)
  expect_false(anyNA(c$community))
  expect_equal(sort(unique(c$community)), seq_len(max(c$community)))
  expect_equal(sum(c$community == 1), max(table(c$community)))  # 1 = the largest
  expect_equal(network_communities(tables, pe), c)               # reproducible
})
