library(shiny)
source(here::here("R", "mod_data.R"))

test_that("export downloads the database in the seed format", {
  db <- seeded_file_db()
  testServer(mod_data_server, args = list(db_path = db, on_import = \() NULL), {
    exported <- jsonlite::fromJSON(output$export, simplifyVector = FALSE)
    expect_length(exported$projects, 10)
    expect_length(exported$employees, 20)
  })
})

test_that("import replaces the data and reloads; a bad file changes nothing", {
  db <- seeded_file_db()
  imported <- 0
  upload <- \(path) data.frame(name = basename(path), size = file.size(path),
                               type = "application/json", datapath = path)
  testServer(mod_data_server, args = list(db_path = db, on_import = \() imported <<- imported + 1), {
    bad <- tempfile(fileext = ".json")
    writeLines("{ broken", bad)
    session$setInputs(file = upload(bad))
    expect_equal(imported, 0)
    expect_match(import_error(), "not valid JSON")
    expect_match(as.character(output$import_status$html), "nothing has changed")

    seed <- read_seed()
    seed$projects[[project_idx(seed, "CITYPULSE")]]$title <- "Imported title"
    session$setInputs(file = upload(write_seed(seed)))
    expect_equal(imported, 1)
    expect_null(import_error())
    expect_true("Imported title" %in% project_titles(db))
  })
})
