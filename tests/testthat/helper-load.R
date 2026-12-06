library(dplyr)
library(tidyr)
library(purrr)
library(lubridate)

for (f in c("db.R", "read.R", "derive.R", "validate.R", "theme.R", "insights.R", "search.R")) source(here::here("R", f))

# The tests run against the course dataset, which is not in the repository.
seed_path <- here::here("data", "seed.json")
if (!file.exists(seed_path)) {
  stop("Tests need data/seed.json. Copy the course dataset into data/ first (see README).",
       call. = FALSE)
}
read_seed <- function() jsonlite::fromJSON(seed_path, simplifyVector = FALSE)

# Fresh in-memory database loaded from `seed` (path or list).
new_db <- function(seed = seed_path) {
  con <- db_connect(":memory:")
  import_seed(con, seed)
  con
}

project_idx <- function(seed, acronym) which(map_chr(seed$projects, "acronym") == acronym)

# File databases for the Import / export tests (replace_database(), R/mod_data.R).
seeded_file_db <- function() {
  path <- tempfile(fileext = ".sqlite")
  con <- db_connect(path)
  import_seed(con, seed_path)
  DBI::dbDisconnect(con)
  path
}
write_seed <- function(seed) {
  path <- tempfile(fileext = ".json")
  jsonlite::write_json(seed, path, auto_unbox = TRUE, null = "null", na = "null", digits = NA)
  path
}
project_titles <- function(db) {
  con <- db_connect(db)
  on.exit(DBI::dbDisconnect(con))
  sort(read_projects(con)$title)
}
