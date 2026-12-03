# "Find an expert": who knows about a topic, through which projects, with which
# partners. Answers the brief's questions 1 and 3:
#   "Who has done something with X, and which companies did we work with on it?"
#   "Who is the right colleague to ask about explainable AI in healthcare?"
#
# This is keyword search, not an embedding model: it runs locally, needs no
# training data, and every hit can be explained (which skill, which project,
# which words in the bio). To still find "home-care" for "healthcare", words
# match on shared prefixes and on parts of compound words (see word_matches()).

SEARCH_STOPWORDS <- c(
  "a", "an", "and", "about", "at", "by", "can", "do", "does", "done", "for", "from",
  "has", "have", "in", "into", "is", "it", "know", "knows", "of", "on", "or", "our",
  "something", "the", "to", "we", "what", "who", "with", "which", "whom"
)

#' Split text into lower-case search words
#'
#' @param text Character vector; all elements are pooled.
#' @return Unique words of at least two characters, stop words removed.
search_words <- function(text) {
  words <- unlist(strsplit(tolower(paste(text, collapse = " ")), "[^a-z0-9]+"))
  unique(words[nchar(words) >= 2 & !words %in% SEARCH_STOPWORDS])
}

#' Does a query word match any of a set of text words?
#'
#' Three rules, so the search is forgiving without an embedding model:
#' an exact match ("ai" = "ai"); the same first five letters for longer words
#' ("explainable" ~ "explanations"); or one word inside the other for words of
#' four letters or more ("healthcare" contains "care", "forecasting" is inside
#' "forecastingmodels").
#'
#' @param term One query word.
#' @param words Text words from [search_words()].
word_matches <- function(term, words) {
  if (length(words) == 0) return(FALSE)
  if (term %in% words) return(TRUE)
  long <- words[nchar(words) >= 5]
  if (nchar(term) >= 5 && any(substr(long, 1, 5) == substr(term, 1, 5))) return(TRUE)
  if (nchar(term) >= 4) {
    w4 <- words[nchar(words) >= 4]
    if (any(vapply(w4, \(w) grepl(w, term, fixed = TRUE) || grepl(term, w, fixed = TRUE), logical(1)))) {
      return(TRUE)
    }
  }
  FALSE
}

#' Find people, projects and partners for a topic
#'
#' Per query word, a person scores for a matching skill (3 + level: basic 4 …
#' expert 7), for a matching non-rejected project they work on (3, or 4 when
#' responsible), and for a match in their bio or job title (2). People are ranked
#' first by how many query words they cover, then by score.
#'
#' @param query Free text, e.g. "explainable AI in healthcare".
#' @param tables Named list from [read_all()].
#' @param projects_eff Result of [projects_eff()] (effective status).
#' @return `list(terms, people, projects, partners)`:
#'   `people`: active employees with `email`, `name`, `group`, `covered`
#'   (query words matched), `score`, `skills`, `projects`, `bio_hit`, `partners`
#'   and `free` (no running project); `projects`: matching projects with
#'   `acronym`, `title`, `eff_status`, `partners`; `partners`: companies on the
#'   matching projects with the projects (`via`).
expert_search <- function(query, tables, projects_eff) {
  terms <- search_words(query)
  empty <- list(terms = terms, people = tibble::tibble(), projects = tibble::tibble(),
                partners = tibble::tibble())
  if (length(terms) == 0) return(empty)

  t <- tables
  level_num <- \(lvl) match(as.character(lvl), SKILL_LEVELS)
  hits_for <- \(text) terms[vapply(terms, word_matches, logical(1), words = search_words(text))]

  # Projects: which query words each non-rejected project matches, and its partners.
  partners_of <- t$participates_in |>
    dplyr::inner_join(t$works_at, by = "external_contact") |>
    dplyr::distinct(project, company)
  proj <- projects_eff |>
    dplyr::filter(eff_status != "rejected") |>
    dplyr::mutate(hits = purrr::pmap(list(acronym, title, description), \(a, ti, de) hits_for(c(a, ti, de))))
  proj_hit <- dplyr::filter(proj, lengths(hits) > 0)

  # Skills: which query words each skill name matches.
  skill_hits <- t$skill |>
    dplyr::mutate(hits = purrr::map(name, hits_for)) |>
    dplyr::filter(lengths(hits) > 0)

  primary <- primary_group_of(t$member_of)
  running <- projects_eff$acronym[projects_eff$eff_status == "running"]
  people <- t$employee |> dplyr::filter(active)

  rows <- purrr::pmap(people, function(email, first_name, last_name, job_title, bio, ...) {
    my_skills <- t$has_skill |>
      dplyr::filter(employee == email) |>
      dplyr::mutate(key = tolower(as.character(skill))) |>
      dplyr::inner_join(dplyr::mutate(skill_hits, key = tolower(name)), by = "key")
    my_work <- t$works_on |> dplyr::filter(employee == email)
    my_proj <- proj_hit |> dplyr::inner_join(my_work, by = c("acronym" = "project"))
    bio_terms <- hits_for(c(job_title, bio))

    score <- 0
    covered <- character()
    for (term in terms) {
      s_skill <- my_skills |> dplyr::filter(purrr::map_lgl(hits, \(h) term %in% h))
      s_proj <- my_proj |> dplyr::filter(purrr::map_lgl(hits, \(h) term %in% h))
      pts <- (if (nrow(s_skill)) 3 + max(level_num(s_skill$level)) else 0) +
        (if (nrow(s_proj)) 3 + any(s_proj$role == "responsible") else 0) +
        (if (term %in% bio_terms) 2 else 0)
      if (pts > 0) covered <- c(covered, term)
      score <- score + pts
    }
    if (score == 0) return(NULL)

    tibble::tibble(
      email = email,
      name = paste(first_name, last_name),
      group = primary$group[match(email, primary$employee)],
      covered = length(covered),
      score = score,
      skills = if (nrow(my_skills) == 0) "" else
        paste(unique(paste0(my_skills$name, " (", my_skills$level, ")")), collapse = ", "),
      projects = paste(unique(my_proj$acronym), collapse = ", "),
      bio_hit = length(bio_terms) > 0,
      partners = paste(sort(unique(partners_of$company[partners_of$project %in% my_proj$acronym])),
                       collapse = ", "),
      free = !any(my_work$project %in% running)
    )
  })
  found <- dplyr::bind_rows(rows)
  if (nrow(found) > 0) found <- dplyr::arrange(found, dplyr::desc(covered), dplyr::desc(score), name)

  projects <- proj_hit |>
    dplyr::mutate(covered = lengths(hits)) |>
    dplyr::arrange(dplyr::desc(covered), acronym) |>
    dplyr::transmute(
      acronym, title, eff_status,
      partners = purrr::map_chr(acronym, \(a) paste(sort(partners_of$company[partners_of$project == a]),
                                                     collapse = ", "))
    )
  partners <- partners_of |>
    dplyr::filter(project %in% projects$acronym) |>
    dplyr::summarise(via = paste(sort(project), collapse = ", "), n = dplyr::n(), .by = company) |>
    dplyr::arrange(dplyr::desc(n), company) |>
    dplyr::select(company, via)

  list(terms = terms, people = found, projects = projects, partners = partners)
}
