con <- new_db()
tables <- read_all(con)
DBI::dbDisconnect(con)
pe <- projects_eff(tables$project, tables$funds_group, as.Date("2026-12-08"))

test_that("search words drop stop words and punctuation", {
  expect_equal(search_words("Who knows about explainable AI in healthcare?"),
               c("explainable", "ai", "healthcare"))
  expect_equal(search_words(""), character())
})

test_that("word matching: exact, shared prefix, compound parts", {
  expect_true(word_matches("ai", c("ai", "audit")))
  expect_false(word_matches("ai", c("air", "chair")))
  expect_true(word_matches("explainable", c("explanations")))
  expect_true(word_matches("healthcare", c("home", "care")))
  expect_false(word_matches("energy", c("heat", "pump")))
})

test_that("explainable AI in healthcare finds Bram first, with XAICARE and its partners", {
  r <- expert_search("explainable AI in healthcare", tables, pe)
  expect_equal(r$people$name[1], "Bram Wouters")
  expect_match(r$people$skills[1], "Explainable AI \\(expert\\)")
  expect_equal(r$projects$acronym[1], "XAICARE")
  expect_true(all(c("Zorgnet Hageland vzw", "Vlaams Instituut voor Datatechnologie") %in%
                    r$partners$company))
})

test_that("rejected projects are never a reason, and an unknown topic finds nothing", {
  r <- expert_search("computer vision shelf", tables, pe)
  expect_false("SHELFVISION" %in% r$projects$acronym)
  empty <- expert_search("zzz", tables, pe)
  expect_equal(nrow(empty$people), 0)
  expect_equal(nrow(expert_search("", tables, pe)$people), 0)
})
