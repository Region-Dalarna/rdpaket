skip_if_not_installed("gert")

# Ett lokalt "origin" (bart repo) + en klonad arbetskopia - äkta push/pull mot en riktig,
# lokal remote, utan nätverk eller GitHub-token (rddeploy_pat() mockas bort).
gor_klonat_repo <- function(namn = "app") {
  grund <- withr::local_tempdir(.local_envir = parent.frame())
  bart <- file.path(grund, "origin.git")
  gert::git_init(bart, bare = TRUE)

  d <- file.path(grund, namn)
  gert::git_clone(bart, d)
  writeLines("a", file.path(d, "f.txt"))
  gert::git_add(".", repo = d)
  gert::git_commit("init", author = "t <t@t.se>", committer = "t <t@t.se>", repo = d)
  gert::git_push(remote = "origin", repo = d, set_upstream = TRUE)

  list(grund = grund, repo = namn, d = d, bart = bart)
}

test_that("github_commit_push: committar och pushar faktiska ändringar", {
  testthat::local_mocked_bindings(rddeploy_pat = function(...) invisible("dummy"))
  r <- gor_klonat_repo()
  writeLines("b", file.path(r$d, "nyfil.txt"))

  resultat <- suppressMessages(github_commit_push(r$repo, grundsokvag = r$grund, pull_forst = FALSE))
  expect_true(resultat)
  expect_equal(nrow(gert::git_status(repo = r$d)), 0)

  logg <- gert::git_log(max = 1, repo = r$d)
  ab <- gert::git_ahead_behind(repo = r$d)
  expect_identical(ab$local, ab$upstream)   # faktiskt pushat, inte bara committat
})

test_that("github_commit_push: inget att committa och inget opushat -> FALSE, ingen push", {
  testthat::local_mocked_bindings(rddeploy_pat = function(...) invisible("dummy"))
  r <- gor_klonat_repo()
  resultat <- suppressMessages(github_commit_push(r$repo, grundsokvag = r$grund, pull_forst = FALSE))
  expect_false(resultat)
})

test_that("github_commit_push: inget NYTT att committa, men opushade commits sedan tidigare -> pushar ändå", {
  testthat::local_mocked_bindings(rddeploy_pat = function(...) invisible("dummy"))
  r <- gor_klonat_repo()

  # Simulerar precis det läge som orsakade felet i praktiken: en commit som gjordes lokalt
  # (t.ex. av shinyapp_uppdatera_paket()) men vars push misslyckades - inga ohanterade
  # ändringar i arbetskopian, bara en commit som ligger steget före origin.
  writeLines("c", file.path(r$d, "annu_en_fil.txt"))
  gert::git_add(".", repo = r$d)
  gert::git_commit("opushad sedan tidigare", author = "t <t@t.se>", committer = "t <t@t.se>", repo = r$d)
  expect_equal(nrow(gert::git_status(repo = r$d)), 0)   # inget OHANTERAT - men opushat

  resultat <- suppressMessages(github_commit_push(r$repo, grundsokvag = r$grund, pull_forst = FALSE))
  expect_true(resultat)
  ab <- gert::git_ahead_behind(repo = r$d)
  expect_identical(ab$local, ab$upstream)
})

test_that("intern_har_opushade_commits: TRUE när lokal och origin skiljer sig, FALSE annars", {
  r <- gor_klonat_repo()
  expect_false(intern_har_opushade_commits(r$d))

  writeLines("c", file.path(r$d, "en_fil.txt"))
  gert::git_add(".", repo = r$d)
  gert::git_commit("en commit", author = "t <t@t.se>", committer = "t <t@t.se>", repo = r$d)
  expect_true(intern_har_opushade_commits(r$d))
})
