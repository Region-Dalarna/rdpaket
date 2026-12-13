skip_if_not_installed("gert")

# Bygger ett repo med en RIKTIG merge-konflikt: en gren ("temp") och
# huvudgrenen ändrar samma rad i f.txt på olika sätt, och mergen körs direkt
# (CLI) så att repot verkligen står i konfliktläge när testet tar vid.
gor_konflikt_repo <- function(namn = "app") {
  grund <- withr::local_tempdir(.local_envir = parent.frame())
  d <- file.path(grund, namn)
  dir.create(d)

  skriv_commit <- function(txt, msg) {
    writeLines(txt, file.path(d, "f.txt"))
    gert::git_add(".", repo = d)
    gert::git_commit(msg, author = "t <t@t.se>", committer = "t <t@t.se>", repo = d)
  }

  gert::git_init(d)
  skriv_commit(c("a", "b", "c"), "init")
  huvudgren <- gert::git_branch(repo = d)

  gert::git_branch_create("temp", repo = d, checkout = TRUE)
  skriv_commit(c("a", "B-TEMP", "c"), "temp-andring")

  gert::git_branch_checkout(huvudgren, repo = d)
  skriv_commit(c("a", "B-HUVUD", "c"), "huvud-andring")

  system2("git", c("-C", d, "merge", "temp"), stdout = NULL, stderr = NULL)
  list(grund = grund, repo = namn, d = d)
}

test_that("github_los_konflikt: inga konflikter -> FALSE utan ändring", {
  grund <- withr::local_tempdir()
  d <- file.path(grund, "ren")
  dir.create(d)
  gert::git_init(d)
  writeLines("x", file.path(d, "f.txt"))
  gert::git_add(".", repo = d)
  gert::git_commit("init", author = "t <t@t.se>", committer = "t <t@t.se>", repo = d)

  expect_false(suppressMessages(github_los_konflikt("ren", grundsokvag = grund)))
})

test_that("github_los_konflikt: strategi = 'behall_lokalt' väljer lokal sida för alla filer", {
  r <- gor_konflikt_repo()
  expect_equal(nrow(gert::git_conflicts(repo = r$d)), 1)

  resultat <- suppressMessages(
    github_los_konflikt(r$repo, grundsokvag = r$grund, strategi = "behall_lokalt")
  )
  expect_true(resultat)
  expect_equal(nrow(suppressWarnings(gert::git_conflicts(repo = r$d))), 0)
  expect_identical(readLines(file.path(r$d, "f.txt")), c("a", "B-HUVUD", "c"))
  expect_equal(nrow(gert::git_status(repo = r$d)), 0)
})

test_that("github_los_konflikt: strategi = 'behall_inkommande' väljer inkommande sida", {
  r <- gor_konflikt_repo()

  resultat <- suppressMessages(
    github_los_konflikt(r$repo, grundsokvag = r$grund, strategi = "behall_inkommande")
  )
  expect_true(resultat)
  expect_identical(readLines(file.path(r$d, "f.txt")), c("a", "B-TEMP", "c"))
})

test_that("github_los_konflikt: eget commit_txt används", {
  r <- gor_konflikt_repo()
  suppressMessages(
    github_los_konflikt(r$repo, grundsokvag = r$grund, strategi = "behall_lokalt",
                       commit_txt = "Min egen konfliktlösning")
  )
  logg <- gert::git_log(max = 1, repo = r$d)
  expect_match(logg$message[1], "^Min egen konfliktlösning", fixed = FALSE)
})

test_that("intern_konflikt_avbryt: återställer repot till före mergen", {
  r <- gor_konflikt_repo()
  expect_true(file.exists(file.path(r$d, ".git", "MERGE_HEAD")))

  intern_konflikt_avbryt(r$d)

  expect_false(file.exists(file.path(r$d, ".git", "MERGE_HEAD")))
  expect_equal(nrow(gert::git_status(repo = r$d)), 0)
  expect_identical(readLines(file.path(r$d, "f.txt")), c("a", "B-HUVUD", "c"))
})

test_that("intern_git_blob: läser innehåll vid ref, NULL om det saknas", {
  r <- gor_konflikt_repo()
  lokalt     <- intern_git_blob(r$d, ":2", "f.txt")
  inkommande <- intern_git_blob(r$d, ":3", "f.txt")
  expect_identical(lokalt, c("a", "B-HUVUD", "c"))
  expect_identical(inkommande, c("a", "B-TEMP", "c"))
  expect_null(intern_git_blob(r$d, "HEAD", "finns-inte.txt"))
})
