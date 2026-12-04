# Story-driven calculations: who could step in, what happens when someone leaves,
# partners and capacity. Plain functions, no Shiny.

OPEN_STATUSES <- c("running", "approved", "submitted")

full_name <- function(employees, email) {
  idx <- match(email, employees$email)
  paste(employees$first_name[idx], employees$last_name[idx])
}

primary_group_of <- function(member_of) {
  member_of |>
    dplyr::slice_max(percentage, by = employee, n = 1, with_ties = FALSE) |>
    dplyr::select(employee, group = research_group)
}

# ---- skill similarity ("who could step in") --------------------------------

#' Skill vectors of the active employees
#'
#' @param has_skill Tibble from [read_has_skill()].
#' @param employees Tibble from [read_employees()].
#' @return Matrix, one row per active employee (email) and one column per
#'   skill, with the level scored basic 1 to expert 4 and 0 for "no skill".
skill_vectors <- function(has_skill, employees) {
  emails <- employees$email[employees$active]
  skills <- sort(unique(as.character(has_skill$skill)))
  m <- matrix(0, length(emails), length(skills), dimnames = list(emails, skills))
  hs <- has_skill[has_skill$employee %in% emails, ]
  m[cbind(match(hs$employee, emails), match(hs$skill, skills))] <- as.integer(hs$level)
  m
}

# Rare skills weigh more: a skill only one person has says more than a common one.
skill_weights <- function(m) {
  holders <- colSums(m > 0)
  log((nrow(m) + 1) / (holders + 1)) + 1
}

cosine <- function(a, b) {
  d <- sqrt(sum(a^2)) * sqrt(sum(b^2))
  if (d == 0) 0 else sum(a * b) / d
}

#' Colleagues whose skills are closest to the leaver
#'
#' Cosine similarity on skill vectors (level 1 to 4) weighted by skill rarity.
#' This is a similarity-based recommendation, not a trained model.
#'
#' @param leaver Email of the person leaving.
#' @param tables Named list from [read_all()].
#' @param projects_eff Result of [projects_eff()].
#' @return One row per colleague, best match first: `email`, `name`, `group`,
#'   `similarity` (0 to 1), `shared` (skills both have, strongest first),
#'   `gaps` (the leaver's skills the colleague lacks or holds at a lower level)
#'   and `free` (no running project).
stand_ins <- function(leaver, tables, projects_eff) {
  m <- skill_vectors(tables$has_skill, tables$employee)
  empty <- dplyr::tibble(email = character(), name = character(), group = character(),
                         similarity = numeric(), shared = character(), gaps = character(),
                         free = logical())
  if (!leaver %in% rownames(m)) return(empty)

  w <- skill_weights(m)
  a <- m[leaver, ]
  level_txt <- \(score) c("none", SKILL_LEVELS)[score + 1]
  busy <- tables$works_on$employee[tables$works_on$project %in%
    projects_eff$acronym[projects_eff$eff_status == "running"]]
  groups <- primary_group_of(tables$member_of)

  rows <- purrr::map(setdiff(rownames(m), leaver), \(e) {
    b <- m[e, ]
    shared <- names(sort(w^2 * a * b, decreasing = TRUE))[order(-(w^2 * a * b))]
    shared <- shared[(a * b)[shared] > 0]
    gap <- names(sort(w * (a > b) * a, decreasing = TRUE))
    gap <- gap[(a > b)[gap]]
    dplyr::tibble(
      email = e,
      similarity = round(cosine(a * w, b * w), 3),
      shared = paste(utils::head(sprintf("%s (%s)", shared, level_txt(b[shared])), 3), collapse = ", "),
      gaps = paste(utils::head(sprintf("%s (%s vs %s)", gap, level_txt(b[gap]), level_txt(a[gap])), 3),
                   collapse = ", "),
      free = !e %in% busy
    )
  }) |> dplyr::bind_rows()

  rows |>
    dplyr::mutate(name = full_name(tables$employee, email)) |>
    dplyr::left_join(groups, by = c("email" = "employee")) |>
    dplyr::arrange(dplyr::desc(similarity), name) |>
    dplyr::select(email, name, group, similarity, shared, gaps, free)
}

#' What is lost when someone leaves
#'
#' @param leaver Email of the person leaving.
#' @param tables Named list from [read_all()].
#' @param projects_eff Result of [projects_eff()].
#' @return `list(lost, thin, led, contacts)`:
#'   `lost` skills nobody else holds, `thin` skills left with a single holder,
#'   `led` projects the person is responsible for (with `open` = still running,
#'   approved or submitted), `contacts` external contacts on those open projects.
leave_impact <- function(leaver, tables, projects_eff) {
  active <- tables$employee$email[tables$employee$active]
  hs <- tables$has_skill[tables$has_skill$employee %in% setdiff(active, leaver), ]
  holders_left <- table(factor(as.character(tables$has_skill$skill[tables$has_skill$employee %in% active]),
                               levels = as.character(tables$skill$name)))
  holders_left <- holders_left - table(factor(as.character(tables$has_skill$skill[tables$has_skill$employee == leaver]),
                                              levels = names(holders_left)))
  mine <- tables$has_skill[tables$has_skill$employee == leaver, ]

  lost <- mine |>
    dplyr::filter(holders_left[as.character(skill)] == 0) |>
    dplyr::transmute(skill = as.character(skill), level = as.character(level))
  thin <- mine |>
    dplyr::filter(holders_left[as.character(skill)] == 1) |>
    dplyr::transmute(skill = as.character(skill), level = as.character(level))

  led <- tables$works_on |>
    dplyr::filter(employee == leaver, role == "responsible") |>
    dplyr::inner_join(projects_eff, by = c("project" = "acronym")) |>
    dplyr::transmute(project, eff_status, open = eff_status %in% OPEN_STATUSES)

  contacts <- tables$participates_in |>
    dplyr::filter(project %in% led$project[led$open]) |>
    dplyr::left_join(tables$external_contact, by = c("external_contact" = "email")) |>
    dplyr::left_join(tables$works_at, by = "external_contact") |>
    dplyr::transmute(contact = paste(first_name, last_name), company, project, role)

  list(lost = lost, thin = thin, led = led, contacts = contacts)
}

# ---- rare skills (Q5) -------------------------------------------------------

#' Skills held by few employees
#'
#' @param tables Named list from [read_all()].
#' @param category Skill category; `NULL` means all.
#' @param max_holders Keep skills held by at most this many active employees
#'   (at any level).
#' @param min_level Keep skills whose best holder has at least this level.
#' @return `skill`, `category`, `holders`, `who` (with level), `best_level`,
#'   fewest holders first.
rare_skills_table <- function(tables, category = NULL, max_holders = 1, min_level = "basic") {
  active <- tables$employee$email[tables$employee$active]
  keep_category <- category
  tables$has_skill |>
    dplyr::filter(employee %in% active) |>
    dplyr::mutate(skill = as.character(skill),
                  who = sprintf("%s (%s)", full_name(tables$employee, employee), level)) |>
    dplyr::summarise(holders = dplyr::n(), who = paste(sort(who), collapse = ", "),
                     best_level = max(level), .by = skill) |>
    dplyr::left_join(dplyr::mutate(tables$skill, name = as.character(name)), by = c("skill" = "name")) |>
    dplyr::filter(holders <= max_holders, best_level >= min_level,
                  is.null(keep_category) | category %in% keep_category) |>
    dplyr::arrange(holders, skill) |>
    dplyr::select(skill, category, holders, who, best_level)
}

# ---- key contacts (Q1) ------------------------------------------------------

#' External contacts that take part in several projects
#'
#' @param graph Result of [build_graph()] / [filter_graph()], so the sidebar
#'   filters apply.
#' @param min_projects Minimum number of projects.
#' @return `id` (node id), `contact`, `company`, `projects` (count) and
#'   `involvement` ("CITYPULSE (funding_partner), ..."), most projects first.
key_contacts_table <- function(graph, min_projects = 2) {
  parts <- graph$edges |>
    dplyr::filter(type == "participates_in") |>
    dplyr::mutate(project = sub("^proj:", "", to), role = attr)
  graph$nodes |>
    dplyr::filter(type == "contact") |>
    dplyr::inner_join(parts, by = c("id" = "from")) |>
    dplyr::summarise(
      projects = dplyr::n(),
      involvement = paste(sprintf("%s (%s)", sort(project), role[order(project)]), collapse = ", "),
      .by = c(id, label, group)
    ) |>
    dplyr::filter(projects >= min_projects) |>
    dplyr::arrange(dplyr::desc(projects), label) |>
    dplyr::transmute(id, contact = label, company = group, projects, involvement)
}

# ---- capacity (Q8) ----------------------------------------------------------

AVAILABILITY <- c("free now", "free in window", "busy")

#' Last day of the look-ahead window
#'
#' @param ref_date Reference date.
#' @param months Window length in months.
#' @return The date `months` calendar months after `ref_date`.
window_end <- function(ref_date, months) {
  as.Date(ref_date) %m+% base::months(months)
}

#' When each employee of some research groups runs out of project work
#'
#' A forecast from the planned dates of running and approved projects: no new
#' projects and no submitted applications. Someone counts for every group they
#' belong to, whatever their share. A project that starts after the window
#' does not make someone busy in it; it is listed as `next_project`.
#'
#' @param tables Named list from [read_all()].
#' @param projects_eff Result of [projects_eff()].
#' @param group Research groups; `NULL` means all.
#' @param months Look this many months ahead of `ref_date`.
#' @param ref_date Reference date.
#' @return One row per active employee in the groups: `email`, `name`,
#'   `groups` (e.g. "HCD 70%, SET 30%"), `busy_until` (end of the last project
#'   that starts within the window, `NA` when there is none), `free_from`,
#'   `projects` (those projects with their end dates), `next_project`, `status`
#'   (factor: "free now", "free in window" or "busy") and `when` (a short
#'   label). Sorted by `free_from`, then name.
staff_availability <- function(tables, projects_eff, group = NULL, months = 6, ref_date = Sys.Date()) {
  keep_group <- group
  ref_date <- as.Date(ref_date)
  horizon <- window_end(ref_date, months)

  in_groups <- tables$member_of$employee[is.null(keep_group) |
                                           tables$member_of$research_group %in% keep_group]
  shares <- tables$member_of |>
    dplyr::arrange(employee, dplyr::desc(percentage), research_group) |>
    dplyr::summarise(groups = paste0(research_group, " ", percentage, "%", collapse = ", "),
                     .by = employee)

  work <- tables$works_on |>
    dplyr::inner_join(projects_eff, by = c("project" = "acronym")) |>
    dplyr::filter(eff_status %in% c("running", "approved"),
                  !is.na(start_date), !is.na(end_date))
  busy <- work |>
    dplyr::filter(start_date <= horizon) |>
    dplyr::arrange(end_date) |>
    dplyr::summarise(busy_until = max(end_date),
                     projects = paste(project, "to", end_date, collapse = ", "),
                     .by = employee)
  upcoming <- work |>
    dplyr::filter(start_date > horizon) |>
    dplyr::slice_min(start_date, by = employee, n = 1, with_ties = FALSE) |>
    dplyr::transmute(employee, next_project = paste(project, "from", start_date))

  tables$employee |>
    dplyr::filter(active, email %in% in_groups | is.null(keep_group)) |>
    dplyr::left_join(shares, by = c("email" = "employee")) |>
    dplyr::left_join(busy, by = c("email" = "employee")) |>
    dplyr::left_join(upcoming, by = c("email" = "employee")) |>
    dplyr::transmute(
      email, name = paste(first_name, last_name), groups, busy_until,
      free_from = dplyr::coalesce(busy_until + 1, ref_date),
      projects, next_project,
      status = factor(dplyr::case_when(is.na(busy_until) ~ "free now",
                                       free_from <= horizon ~ "free in window",
                                       TRUE ~ "busy"), levels = AVAILABILITY),
      when = dplyr::case_when(status == "free now" ~ "free now",
                              status == "free in window" ~ paste("free from", free_from),
                              TRUE ~ paste("busy until", busy_until))
    ) |>
    dplyr::arrange(free_from, name)
}

#' Employees who are free, or become free within a number of months (Q8)
#'
#' The rows of [staff_availability()] that are not busy at the end of the window.
#'
#' @inheritParams staff_availability
#' @return Same columns as [staff_availability()].
free_staff_table <- function(tables, projects_eff, group = NULL, months = 6, ref_date = Sys.Date()) {
  staff_availability(tables, projects_eff, group, months, ref_date) |>
    dplyr::filter(status != "busy")
}

#' Action title for the free staff view (Q8)
#'
#' @param d Result of [staff_availability()].
#' @param end Last day of the window, from [window_end()].
#' @param who Words for the staff counted, e.g. "SET" (empty for everyone).
#' @return A sentence such as "By 2026-03-01, 8 of 9 SET staff will have no
#'   running project (none already free)".
availability_headline <- function(d, end, who = "") {
  if (nrow(d) == 0) return("No active staff in the selected research groups")
  n_now <- sum(d$status == "free now")
  sprintf("By %s, %d of %d %s will have no running project (%s already free)",
          end, sum(d$status != "busy"), nrow(d), trimws(paste(who, "staff")),
          if (n_now == 0) "none" else n_now)
}

# ---- what if a project ends (Q7) -------------------------------------------

#' Partners left without a running project when a project ends
#'
#' @param tables Named list from [read_all()].
#' @param project Acronym of the project that ends.
#' @param new_end The simulated end date.
#' @param ref_date Reference date.
#' @return `list(contacts, companies, project_after)`; per contact (and company)
#'   the number of other running projects and of other projects in the pipeline
#'   (approved or submitted), and `outcome`: "still linked", "pipeline only" or
#'   "no link left". `project_after` is the project's effective status after.
simulate_project_end <- function(tables, project, new_end, ref_date = Sys.Date()) {
  changed <- tables$project |>
    dplyr::mutate(end_date = dplyr::if_else(acronym == project, as.Date(new_end), end_date))
  after <- projects_eff(changed, tables$funds_group, ref_date)
  others <- after |> dplyr::filter(acronym != project)

  affected <- tables$participates_in |>
    dplyr::filter(project == .env$project) |>
    dplyr::pull(external_contact)

  contacts <- tables$participates_in |>
    dplyr::filter(external_contact %in% affected, project != .env$project) |>
    dplyr::inner_join(others, by = c("project" = "acronym")) |>
    dplyr::summarise(
      other_running = sum(eff_status == "running"),
      other_pipeline = sum(eff_status %in% c("approved", "submitted")),
      .by = external_contact
    )
  contacts <- dplyr::tibble(external_contact = affected) |>
    dplyr::left_join(contacts, by = "external_contact") |>
    dplyr::mutate(dplyr::across(c(other_running, other_pipeline), \(x) dplyr::coalesce(x, 0L))) |>
    dplyr::left_join(tables$works_at, by = "external_contact") |>
    dplyr::left_join(tables$external_contact, by = c("external_contact" = "email")) |>
    dplyr::mutate(contact = paste(first_name, last_name))

  outcome <- \(running, pipeline) dplyr::case_when(
    running > 0 ~ "still linked", pipeline > 0 ~ "pipeline only", TRUE ~ "no link left")

  list(
    contacts = contacts |>
      dplyr::mutate(outcome = outcome(other_running, other_pipeline)) |>
      dplyr::select(id = external_contact, contact, company, department, other_running,
                    other_pipeline, outcome),
    companies = contacts |>
      dplyr::summarise(other_running = sum(other_running), other_pipeline = sum(other_pipeline),
                       contacts = dplyr::n(), .by = company) |>
      dplyr::mutate(outcome = outcome(other_running, other_pipeline)),
    project_after = after$eff_status[after$acronym == project]
  )
}

# ---- partners and headline (Overview) --------------------------------------

#' Partner companies and how recently we worked with them
#'
#' @param tables Named list from [read_all()].
#' @param projects_eff Result of [projects_eff()].
#' @param ref_date Reference date.
#' @return One row per company: `contacts`, `running` (running projects with
#'   them), `pipeline` (approved or submitted projects), `last_end` (end of their
#'   latest started project) and `months_since` (0 while a project runs),
#'   coldest first.
partner_runway <- function(tables, projects_eff, ref_date = Sys.Date()) {
  ref_date <- as.Date(ref_date)
  tables$participates_in |>
    dplyr::inner_join(tables$works_at, by = "external_contact") |>
    dplyr::inner_join(projects_eff, by = c("project" = "acronym")) |>
    dplyr::filter(eff_status != "rejected") |>
    dplyr::summarise(
      contacts = dplyr::n_distinct(external_contact),
      running = dplyr::n_distinct(project[eff_status == "running"]),
      pipeline = dplyr::n_distinct(project[eff_status %in% c("approved", "submitted")]),
      last_end = suppressWarnings(max(end_date[eff_status %in% c("running", "finished")], na.rm = TRUE)),
      .by = company
    ) |>
    dplyr::mutate(months_since = ifelse(running > 0, 0L,
      as.integer(floor(lubridate::time_length(lubridate::interval(last_end, ref_date), "month"))))) |>
    dplyr::mutate(last_end = dplyr::if_else(is.finite(last_end), last_end, as.Date(NA))) |>
    dplyr::arrange(dplyr::desc(months_since), company)
}

#' The numbers behind the Overview headline
#'
#' @param tables Named list from [read_all()].
#' @param projects_eff Result of [projects_eff()].
#' @return `list(stored_running, running, mismatches, projects, idle, staff)`.
headline_stats <- function(tables, projects_eff) {
  active <- tables$employee$email[tables$employee$active]
  running_projects <- projects_eff$acronym[projects_eff$eff_status == "running"]
  on_running <- unique(tables$works_on$employee[tables$works_on$project %in% running_projects])
  list(
    stored_running = sum(projects_eff$status == "running"),
    running = length(running_projects),
    mismatches = sum(projects_eff$status_mismatch),
    projects = nrow(projects_eff),
    idle = length(setdiff(active, on_running)),
    staff = length(active)
  )
}

# ---- arc diagram data -------------------------------------------------------

#' People and shared projects, for the arc diagram
#'
#' @param tables Named list from [read_all()].
#' @param projects_eff Result of [projects_eff()].
#' @return `list(nodes, links)`: nodes are active employees ordered by group
#'   (`id`, `name`, `group`, `colour`, `open_projects`); links join two people on
#'   the same non-rejected project (`source`, `target`, `shared`, `projects`).
collab_arcs <- function(tables, projects_eff) {
  nodes <- tables$employee |>
    dplyr::filter(active) |>
    dplyr::left_join(primary_group_of(tables$member_of), by = c("email" = "employee")) |>
    dplyr::transmute(id = email, name = paste(first_name, last_name), group = dplyr::coalesce(group, "none"),
                     last_name) |>
    dplyr::arrange(group, last_name) |>
    dplyr::mutate(colour = group_colour(group), index = dplyr::row_number() - 1L) |>
    dplyr::select(-last_name)

  team <- tables$works_on |>
    dplyr::filter(project %in% projects_eff$acronym[projects_eff$eff_status != "rejected"],
                  employee %in% nodes$id)
  links <- dplyr::inner_join(team, team, by = "project", relationship = "many-to-many") |>
    dplyr::filter(employee.x < employee.y) |>
    dplyr::summarise(shared = dplyr::n(), projects = paste(sort(project), collapse = ", "),
                     .by = c(employee.x, employee.y)) |>
    dplyr::rename(source = employee.x, target = employee.y)
  list(nodes = nodes, links = links)
}

#' One-sentence summary of what a departure means
#'
#' @param name Display name of the leaver.
#' @param impact Result of [leave_impact()].
leave_headline <- function(name, impact) {
  n_lost <- nrow(impact$lost)
  n_led <- sum(impact$led$open)
  n_contacts <- dplyr::n_distinct(impact$contacts$contact)
  plural <- \(n, one, many) paste(n, if (n == 1) one else many)
  parts <- c(
    if (n_lost > 0) sprintf("%s disappears from the department (%s)",
                            plural(n_lost, "skill", "skills"), paste(impact$lost$skill, collapse = ", ")),
    if (n_led > 0) sprintf("%s loses its lead (%s)", plural(n_led, "open project", "open projects"),
                           paste(impact$led$project[impact$led$open], collapse = ", ")),
    if (n_contacts > 0) sprintf("%s on those projects lose their main contact",
                                plural(n_contacts, "partner contact", "partner contacts"))
  )
  if (length(parts) == 0) return(sprintf("If %s leaves, no skill, open project or partner contact is left exposed.", name))
  sprintf("If %s leaves: %s.", name, paste(parts, collapse = "; "))
}

# ---- shortest path (Q9) -----------------------------------------------------

# Edge cost per relation type for the "weighted" mode: a shared project is a
# closer tie than a shared group, a shared skill the loosest.
PATH_WEIGHTS <- c(works_on = 1, participates_in = 1, works_at = 1, part_of = 1,
                  funds_group = 2, member_of = 2, has_skill = 3)

PATH_MODES <- c(
  "Fewest steps (any relation)" = "fewest",
  "Through shared projects only" = "projects",
  "Closest ties (projects before groups before skills)" = "weighted"
)

#' People and contacts that can be a path start or end
#'
#' @param tables Named list from [read_all()].
#' @return Named character vector of node ids (names are display names).
path_people <- function(tables) {
  emp <- tables$employee[tables$employee$active, ]
  con <- tables$external_contact
  c(stats::setNames(paste0("emp:", emp$email), paste(emp$first_name, emp$last_name)),
    stats::setNames(paste0("con:", con$email), paste(con$first_name, con$last_name, "(partner)")))
}

#' Shortest path between two people in the graph
#'
#' Rejected projects are never used, because they never led to real work.
#'
#' @param graph Result of [build_graph()].
#' @param from,to Node ids (`emp:` or `con:`).
#' @param mode One of [PATH_MODES]: `fewest` (hops), `projects` (only works_on and
#'   participates_in), `weighted` (edge costs from [PATH_WEIGHTS]).
#' @return `list(found, cost, steps, nodes)`; `steps` has `step`, `from`, `relation`,
#'   `to` (labels) and `nodes` the ids along the path.
shortest_path_steps <- function(graph, from, to, mode = "fewest") {
  rejected <- graph$edges$to[graph$edges$eff_status %in% "rejected" & startsWith(graph$edges$to, "proj:")]
  rejected <- unique(c(rejected, graph$edges$from[graph$edges$eff_status %in% "rejected" &
                                                  startsWith(graph$edges$from, "proj:")]))
  edges <- graph$edges |>
    dplyr::filter(!from %in% rejected, !to %in% rejected)
  if (mode == "projects") edges <- dplyr::filter(edges, type %in% c("works_on", "participates_in"))
  edges$weight <- if (mode == "weighted") unname(PATH_WEIGHTS[edges$type]) else 1

  none <- list(found = FALSE, cost = NA_real_, steps = dplyr::tibble(), nodes = character())
  if (from == to || !from %in% graph$nodes$id || !to %in% graph$nodes$id) return(none)

  g <- igraph::graph_from_data_frame(
    dplyr::select(edges, from, to, type, attr, weight), directed = FALSE,
    vertices = graph$nodes[, c("id", "label")]
  )
  p <- igraph::shortest_paths(g, from = from, to = to, weights = igraph::E(g)$weight, output = "both")
  vpath <- names(p$vpath[[1]])
  if (length(vpath) == 0) return(none)
  epath <- igraph::E(g)[p$epath[[1]]]
  label <- stats::setNames(graph$nodes$label, graph$nodes$id)

  list(
    found = TRUE,
    cost = sum(epath$weight),
    nodes = vpath,
    steps = dplyr::tibble(
      step = seq_along(epath),
      from = unname(label[vpath[-length(vpath)]]),
      relation = ifelse(is.na(epath$attr), epath$type, paste0(epath$type, ": ", epath$attr)),
      to = unname(label[vpath[-1]])
    )
  )
}

# ---- skills on running projects (Q10) --------------------------------------
# Q10 (our wording): which skills of [category] are in use, per research group,
# on projects running at [reference date], and who holds them but is on no
# running project? The data does not link projects to the skills they need, so
# a skill counts as in use when someone who holds it works on a running project.

# Running projects per employee at the reference date: `employee`, `projects`.
running_work <- function(tables, projects_eff) {
  running <- projects_eff$acronym[projects_eff$eff_status == "running"]
  tables$works_on |>
    dplyr::filter(project %in% running) |>
    dplyr::summarise(projects = paste(sort(unique(project)), collapse = ", "), .by = employee)
}

# Active holders of the skills in a category, one row per group they belong to.
skill_holders <- function(tables, category = NULL, group = NULL) {
  keep_category <- category
  keep_group <- group
  skills <- tables$skill |>
    dplyr::transmute(skill = as.character(name), category = as.character(category))
  tables$has_skill |>
    dplyr::mutate(skill = as.character(skill)) |>
    dplyr::filter(employee %in% tables$employee$email[tables$employee$active]) |>
    dplyr::inner_join(skills, by = "skill") |>
    dplyr::filter(is.null(keep_category) | category %in% keep_category) |>
    dplyr::inner_join(dplyr::select(tables$member_of, employee, research_group),
                      by = "employee", relationship = "many-to-many") |>
    dplyr::filter(is.null(keep_group) | research_group %in% keep_group)
}

#' Skills in use on running projects, per research group (Q10)
#'
#' Someone counts for every group they belong to, whatever their share (the
#' same rule as Q8). Projects are running by their effective status at the
#' reference date of `projects_eff`.
#'
#' @param tables Named list from [read_all()].
#' @param projects_eff Result of [projects_eff()].
#' @param category Skill category; `NULL` means all.
#' @param group Research groups; `NULL` means all.
#' @return `skill`, `research_group`, `people` (count) and `who` (names with
#'   their running projects), for every skill and group where at least one
#'   holder is on a running project.
skills_on_running <- function(tables, projects_eff, category = NULL, group = NULL) {
  skill_holders(tables, category, group) |>
    dplyr::inner_join(running_work(tables, projects_eff), by = "employee") |>
    dplyr::mutate(name = full_name(tables$employee, employee)) |>
    dplyr::arrange(name) |>
    dplyr::summarise(people = dplyr::n_distinct(employee),
                     who = paste0(name, " (", projects, ")", collapse = ", "),
                     .by = c(skill, research_group)) |>
    dplyr::arrange(skill, research_group)
}

#' Holders of each skill, split by whether they are on a running project (Q10)
#'
#' Supply against use: a skill whose holders are all on no running project is
#' expertise the organisation has but does not use at the reference date.
#'
#' @inheritParams skills_on_running
#' @return One row per skill held by active staff of the groups: `skill`,
#'   `category`, `holders`, `in_use` (holders on a running project), `idle`
#'   (the others), `users` and `idle_who` (names). Most used skills first.
skill_use_split <- function(tables, projects_eff, category = NULL, group = NULL) {
  skill_holders(tables, category, group) |>
    dplyr::distinct(skill, category, employee) |>
    dplyr::left_join(running_work(tables, projects_eff), by = "employee") |>
    dplyr::mutate(name = full_name(tables$employee, employee), on_running = !is.na(projects)) |>
    dplyr::arrange(name) |>
    dplyr::summarise(holders = dplyr::n(), in_use = sum(on_running),
                     users = paste(name[on_running], collapse = ", "),
                     idle_who = paste(name[!on_running], collapse = ", "),
                     .by = c(skill, category)) |>
    dplyr::mutate(idle = holders - in_use, .after = in_use) |>
    dplyr::arrange(dplyr::desc(in_use), dplyr::desc(holders), skill)
}

#' Action title for the skills in use view (Q10)
#'
#' @param split Result of [skill_use_split()].
#' @param ref_date Reference date.
#' @param category Skill category shown; `NULL` means all.
#' @return A sentence such as "On 2025-06-01, 2 of 2 energy skills are in use
#'   on running projects; every holder is on one".
skill_use_headline <- function(split, ref_date, category = NULL) {
  what <- if (is.null(category)) "skills" else paste(category, "skills")
  if (nrow(split) == 0) return(sprintf("Nobody in the selected research groups holds %s", what))
  idle <- unique(unlist(strsplit(split$idle_who[split$idle_who != ""], ", ")))
  used <- sum(split$in_use > 0)
  if (used == 0) {
    return(sprintf("On %s, none of the %d %s is in use: no holder is on a running project",
                   ref_date, nrow(split), what))
  }
  sprintf("On %s, %d of %d %s are in use on running projects; %s", ref_date, used, nrow(split), what,
          if (length(idle) == 0) "every holder is on one"
          else sprintf("%d %s on no running project", length(idle),
                       if (length(idle) == 1) "holder is" else "holders are"))
}

# ---- network models: suggested collaborations and communities --------------

# People who share a non-rejected project, optionally only projects that start
# before `before`.
collab_pairs <- function(tables, projects_eff, before = NULL) {
  ok <- projects_eff |> dplyr::filter(eff_status != "rejected")
  if (!is.null(before)) ok <- dplyr::filter(ok, !is.na(start_date), start_date < before)
  team <- tables$works_on |> dplyr::filter(project %in% ok$acronym)
  dplyr::inner_join(team, team, by = "project", relationship = "many-to-many") |>
    dplyr::filter(employee.x < employee.y) |>
    dplyr::distinct(a = employee.x, b = employee.y)
}

# Score every pair of active people: skill similarity (weighted cosine), and
# how many colleagues they already share (Jaccard of the collaborator sets).
score_pairs <- function(tables, collab) {
  m <- skill_vectors(tables$has_skill, tables$employee)
  w <- skill_weights(m)
  emails <- rownames(m)
  nbrs <- stats::setNames(lapply(emails, \(e) union(collab$b[collab$a == e], collab$a[collab$b == e])), emails)
  pairs <- utils::combn(emails, 2) |> t() |> as.data.frame() |> stats::setNames(c("a", "b"))
  pairs$skill_sim <- mapply(\(a, b) cosine(m[a, ] * w, m[b, ] * w), pairs$a, pairs$b)
  pairs$shared_colleagues <- mapply(\(a, b) length(intersect(nbrs[[a]], nbrs[[b]])), pairs$a, pairs$b)
  pairs$jaccard <- mapply(\(a, b) {
    u <- length(union(nbrs[[a]], nbrs[[b]]))
    if (u == 0) 0 else length(intersect(nbrs[[a]], nbrs[[b]])) / u
  }, pairs$a, pairs$b)
  # Both signals on a 0-1 scale, averaged: no weights to tune on 20 people.
  rank01 <- \(x) if (all(x == x[1])) rep(0, length(x)) else (rank(x) - 1) / (length(x) - 1)
  pairs$score <- (rank01(pairs$skill_sim) + rank01(pairs$jaccard)) / 2
  dplyr::as_tibble(pairs)
}

#' People who have never worked together but probably should
#'
#' Transparent link prediction: pairs without a shared project are ranked by the
#' average of their skill similarity and the overlap of their existing
#' collaborators (friends of friends).
#'
#' @param tables Named list from [read_all()].
#' @param projects_eff Result of [projects_eff()].
#' @param group Research groups the pair must involve; `NULL` means all.
#' @return `a`, `b` (emails), `name_a`, `name_b`, `score`, `shared_skills`,
#'   `via` (colleagues they share), best first.
suggest_collaborations <- function(tables, projects_eff, group = NULL) {
  collab <- collab_pairs(tables, projects_eff)
  pairs <- score_pairs(tables, collab) |>
    dplyr::anti_join(collab, by = c("a", "b"))
  groups <- primary_group_of(tables$member_of)
  keep_group <- group
  if (!is.null(keep_group)) {
    in_group <- groups$employee[groups$group %in% keep_group]
    pairs <- dplyr::filter(pairs, a %in% in_group | b %in% in_group)
  }
  m <- skill_vectors(tables$has_skill, tables$employee)
  w <- skill_weights(m)
  nb <- \(e) union(collab$b[collab$a == e], collab$a[collab$b == e])

  pairs |>
    dplyr::arrange(dplyr::desc(score), dplyr::desc(skill_sim)) |>
    dplyr::mutate(
      name_a = full_name(tables$employee, a), name_b = full_name(tables$employee, b),
      shared_skills = purrr::map2_chr(a, b, \(x, y) {
        s <- names(sort(w^2 * m[x, ] * m[y, ], decreasing = TRUE))
        s <- s[(m[x, ] * m[y, ])[s] > 0]
        paste(utils::head(s, 3), collapse = ", ")
      }),
      via = purrr::map2_chr(a, b, \(x, y) {
        paste(sort(full_name(tables$employee, intersect(nb(x), nb(y)))), collapse = ", ")
      })
    ) |>
    dplyr::select(a, b, name_a, name_b, score, shared_skills, via)
}

#' Backtest of the collaboration suggestions
#'
#' Pretend it is `cutoff`: score pairs using only projects that started before,
#' then check whether pairs that really started working together afterwards rank
#' above pairs that never did (AUC; 0.5 is chance).
#'
#' @param tables Named list from [read_all()].
#' @param projects_eff Result of [projects_eff()].
#' @param cutoff Date splitting past and future.
#' @return `list(auc, positives, negatives)`.
backtest_suggestions <- function(tables, projects_eff, cutoff = as.Date("2024-01-01")) {
  before <- collab_pairs(tables, projects_eff, before = cutoff)
  all_ever <- collab_pairs(tables, projects_eff)
  scored <- score_pairs(tables, before)
  key <- \(d) paste(d$a, d$b)
  new_pairs <- setdiff(key(all_ever), key(before))
  never <- setdiff(key(scored), key(all_ever))
  pos <- scored$score[key(scored) %in% new_pairs]
  neg <- scored$score[key(scored) %in% never]
  auc <- if (length(pos) == 0 || length(neg) == 0) NA_real_ else
    mean(outer(pos, neg, \(p, n) (p > n) + 0.5 * (p == n)))
  list(auc = auc, positives = length(pos), negatives = length(neg))
}

#' Communities of people found from who works with whom
#'
#' Louvain community detection on the shared-project network.
#'
#' @param tables Named list from [read_all()].
#' @param projects_eff Result of [projects_eff()].
#' @return `email`, `community` (integer, 1 = the largest), `research_group`.
network_communities <- function(tables, projects_eff) {
  nodes <- tables$employee$email[tables$employee$active]
  links <- collab_arcs(tables, projects_eff)$links
  g <- igraph::graph_from_data_frame(
    dplyr::transmute(links, from = source, to = target, weight = shared),
    directed = FALSE, vertices = dplyr::tibble(name = nodes)
  )
  set.seed(1)
  comm <- igraph::cluster_louvain(g, weights = igraph::E(g)$weight)
  out <- dplyr::tibble(email = igraph::V(g)$name, community = as.integer(igraph::membership(comm)))
  size_rank <- out |> dplyr::count(community, sort = TRUE) |>
    dplyr::mutate(rank = dplyr::row_number())
  out |>
    dplyr::left_join(size_rank, by = "community") |>
    dplyr::transmute(email, community = rank) |>
    dplyr::left_join(primary_group_of(tables$member_of), by = c("email" = "employee")) |>
    dplyr::rename(research_group = group)
}
