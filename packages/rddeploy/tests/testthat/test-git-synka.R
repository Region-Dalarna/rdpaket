skip_if_not_installed("gert")

# Lokal bar "origin" + två kloner: "min" (den som synkas) och "kollega" (som pushar
# under tiden). Äkta git mot lokal remote; rddeploy_pat() mockas bort.
gor_synk_repon <- function() {
  withr::local_envvar(
    GIT_AUTHOR_NAME = "t", GIT_AUTHOR_EMAIL = "t@t.se",
    GIT_COMMITTER_NAME = "t", GIT_COMMITTER_EMAIL = "t@t.se",
    .local_envir = parent.frame()
  )
  grund <- withr::local_tempdir(.local_envir = parent.frame())
  bart <- file.path(grund, "origin.git")
  gert::git_init(bart, bare = TRUE)

  min <- file.path(grund, "app")
  gert::git_clone(bart, min)
  skriv_commit(min, "f.txt", c("a", "b", "c"), "init")
  gert::git_push(remote = "origin", repo = min, set_upstream = TRUE)

  kollega <- file.path(grund, "kollega")
  gert::git_clone(bart, kollega)
  list(grund = grund, repo = "app", min = min, kollega = kollega)
}

skriv_commit <- function(d, fil, txt, msg) {
  writeLines(txt, file.path(d, fil))
  gert::git_add(".", repo = d)
  gert::git_commit(msg, author = "t <t@t.se>", committer = "t <t@t.se>", repo = d)
}


test_that("github_synka: redan i synk -> TRUE", {
  testthat::local_mocked_bindings(rddeploy_pat = function(...) invisible("dummy"))
  r <- gor_synk_repon()
  expect_true(suppressMessages(github_synka(r$repo, grundsokvag = r$grund)))
})

test_that("github_synka: bara efter GitHub -> snabbspolar", {
  testthat::local_mocked_bindings(rddeploy_pat = function(...) invisible("dummy"))
  r <- gor_synk_repon()
  skriv_commit(r$kollega, "k.txt", "k", "kollega")
  gert::git_push(repo = r$kollega)

  expect_true(suppressMessages(github_synka(r$repo, grundsokvag = r$grund)))
  expect_true(file.exists(file.path(r$min, "k.txt")))
})

test_that("github_synka: bara före GitHub -> pushar", {
  testthat::local_mocked_bindings(rddeploy_pat = function(...) invisible("dummy"))
  r <- gor_synk_repon()
  skriv_commit(r$min, "m.txt", "m", "min")

  expect_true(suppressMessages(github_synka(r$repo, grundsokvag = r$grund)))
  ab <- gert::git_ahead_behind(repo = r$min)
  expect_identical(ab$local, ab$upstream)
})

test_that("github_synka: divergerat (som fetch first) -> rebase och push, bådas filer finns", {
  testthat::local_mocked_bindings(rddeploy_pat = function(...) invisible("dummy"))
  r <- gor_synk_repon()
  skriv_commit(r$kollega, "k.txt", "k", "kollega")
  gert::git_push(repo = r$kollega)
  skriv_commit(r$min, "m.txt", "m", "min")
  expect_error(gert::git_push(repo = r$min))   # reproducerar felet i RStudio

  expect_true(suppressMessages(github_synka(r$repo, grundsokvag = r$grund)))
  expect_true(all(file.exists(file.path(r$min, c("k.txt", "m.txt")))))
  ab <- gert::git_ahead_behind(repo = r$min)
  expect_identical(ab$local, ab$upstream)
  expect_equal(nrow(gert::git_log(max = 10, repo = r$min)[grepl("^Merge", gert::git_log(max = 10, repo = r$min)$message), ]), 0)
  expect_true(any(grepl("^backup-fore-synk-", gert::git_tag_list(repo = r$min)$name)))
})

test_that("github_synka: strategi = 'merge' skapar merge-commit", {
  testthat::local_mocked_bindings(rddeploy_pat = function(...) invisible("dummy"))
  r <- gor_synk_repon()
  skriv_commit(r$kollega, "k.txt", "k", "kollega")
  gert::git_push(repo = r$kollega)
  skriv_commit(r$min, "m.txt", "m", "min")

  expect_true(suppressMessages(github_synka(r$repo, strategi = "merge", grundsokvag = r$grund)))
  logg <- gert::git_log(max = 5, repo = r$min)
  expect_true(any(grepl("^Merge", logg$message)))
})

test_that("github_synka: bara_visa ändrar ingenting", {
  testthat::local_mocked_bindings(rddeploy_pat = function(...) invisible("dummy"))
  r <- gor_synk_repon()
  skriv_commit(r$kollega, "k.txt", "k", "kollega")
  gert::git_push(repo = r$kollega)
  skriv_commit(r$min, "m.txt", "m", "min")
  fore <- gert::git_log(max = 1, repo = r$min)$commit

  expect_false(suppressMessages(github_synka(r$repo, bara_visa = TRUE, grundsokvag = r$grund)))
  expect_identical(gert::git_log(max = 1, repo = r$min)$commit, fore)
  expect_false(file.exists(file.path(r$min, "k.txt")))
})

test_that("github_synka: osparade ändringar -> stannar utan att ändra", {
  testthat::local_mocked_bindings(rddeploy_pat = function(...) invisible("dummy"))
  r <- gor_synk_repon()
  skriv_commit(r$kollega, "k.txt", "k", "kollega")
  gert::git_push(repo = r$kollega)
  writeLines("osparat", file.path(r$min, "o.txt"))

  expect_false(suppressMessages(github_synka(r$repo, grundsokvag = r$grund)))
  expect_false(file.exists(file.path(r$min, "k.txt")))
})

test_that("github_synka: rebase-konflikt avbryts och ersätts av merge i konfliktläge", {
  testthat::local_mocked_bindings(rddeploy_pat = function(...) invisible("dummy"))
  r <- gor_synk_repon()
  skriv_commit(r$kollega, "f.txt", c("a", "KOLLEGA", "c"), "kollega")
  gert::git_push(repo = r$kollega)
  skriv_commit(r$min, "f.txt", c("a", "MIN", "c"), "min")

  expect_false(suppressMessages(github_synka(r$repo, grundsokvag = r$grund)))
  expect_equal(nrow(gert::git_conflicts(repo = r$min)), 1)
  expect_false(dir.exists(file.path(r$min, ".git", "rebase-merge")))

  # ...och github_los_konflikt + github_commit_push tar det vidare
  suppressMessages(github_los_konflikt(r$repo, grundsokvag = r$grund, strategi = "behall_lokalt"))
  expect_true(suppressMessages(github_commit_push(r$repo, grundsokvag = r$grund, pull_forst = FALSE)))
  ab <- gert::git_ahead_behind(repo = r$min)
  expect_identical(ab$local, ab$upstream)
})

test_that("github_commit_push: avvisad push synkas och görs om automatiskt", {
  testthat::local_mocked_bindings(rddeploy_pat = function(...) invisible("dummy"))
  r <- gor_synk_repon()
  skriv_commit(r$kollega, "k.txt", "k", "kollega")
  gert::git_push(repo = r$kollega)
  writeLines("m", file.path(r$min, "m.txt"))

  expect_true(suppressMessages(github_commit_push(r$repo, grundsokvag = r$grund, pull_forst = FALSE)))
  expect_true(all(file.exists(file.path(r$min, c("k.txt", "m.txt")))))
  ab <- gert::git_ahead_behind(repo = r$min)
  expect_identical(ab$local, ab$upstream)
})

test_that("github_synka: två synkar inom samma sekund ger olika backup-taggar", {
  testthat::local_mocked_bindings(rddeploy_pat = function(...) invisible("dummy"))
  r <- gor_synk_repon()
  skriv_commit(r$kollega, "k1.txt", "k", "kollega 1")
  gert::git_push(repo = r$kollega)
  gert::git_tag_create(format(Sys.time(), "backup-fore-synk-%Y%m%d-%H%M%S"),
                       message = "x", repo = r$min)
  # en tagg med samma tidsstämpel (eller nästa sekund) får inte stoppa synken
  expect_true(suppressMessages(github_synka(r$repo, grundsokvag = r$grund)))
})
