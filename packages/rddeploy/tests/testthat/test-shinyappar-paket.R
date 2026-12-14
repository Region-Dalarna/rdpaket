skip_if_not_installed("gert")

gor_renv_repo <- function(lock = NULL, namn = "app") {
  grund <- withr::local_tempdir(.local_envir = parent.frame())
  d <- file.path(grund, namn)
  dir.create(d)
  gert::git_init(d)
  if (!is.null(lock)) {
    writeLines(jsonlite::toJSON(lock, auto_unbox = TRUE, pretty = TRUE), file.path(d, "renv.lock"))
    gert::git_add(".", repo = d)
    gert::git_commit("init", author = "t <t@t.se>", committer = "t <t@t.se>", repo = d)
  }
  list(grund = grund, repo = namn, d = d)
}

exempel_lock <- function(version = "0.0.0.9014") {
  list(
    R = list(Version = "4.5.0"),
    Packages = list(
      rdshinyappar = list(Package = "rdshinyappar", Version = version, Source = "GitHub"),
      shiny = list(Package = "shiny", Version = "1.9.1", Source = "Repository")
    )
  )
}

test_that("intern_renv_lock_version läser rätt version, NA om paketet saknas", {
  r <- gor_renv_repo(exempel_lock("0.0.0.9014"))
  expect_equal(intern_renv_lock_version(file.path(r$d, "renv.lock"), "rdshinyappar"), "0.0.0.9014")
  expect_true(is.na(intern_renv_lock_version(file.path(r$d, "renv.lock"), "finns_inte")))
})

test_that("intern_uppdatera_paket_i_app hoppar över appar utan git-repo", {
  grund <- withr::local_tempdir()
  dir.create(file.path(grund, "ingetrepo"))
  resultat <- intern_uppdatera_paket_i_app("ingetrepo", "rdshinyappar", grund, pusha = FALSE, github_pat = "")
  expect_equal(resultat$status, "hoppar_over_ej_repo")
})

test_that("intern_uppdatera_paket_i_app hoppar över appar utan renv.lock", {
  r <- gor_renv_repo(lock = NULL)
  resultat <- intern_uppdatera_paket_i_app(r$repo, "rdshinyappar", r$grund, pusha = FALSE, github_pat = "")
  expect_equal(resultat$status, "hoppar_over_ingen_renv")
})

test_that("intern_uppdatera_paket_i_app hoppar över appar som inte använder paketet", {
  r <- gor_renv_repo(exempel_lock())
  resultat <- intern_uppdatera_paket_i_app(r$repo, "ett_paket_som_inte_finns", r$grund,
                                           pusha = FALSE, github_pat = "")
  expect_equal(resultat$status, "hoppar_over_saknar_paketet")
})

test_that("intern_uppdatera_paket_i_app hoppar över appar med ohanterade ändringar", {
  r <- gor_renv_repo(exempel_lock())
  writeLines("rör", file.path(r$d, "ny_ocommittad_fil.txt"))
  resultat <- intern_uppdatera_paket_i_app(r$repo, "rdshinyappar", r$grund, pusha = FALSE, github_pat = "")
  expect_equal(resultat$status, "hoppar_over_ohanterade_andringar")
  expect_equal(resultat$fran_version, "0.0.0.9014")
})
