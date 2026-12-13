skip_if_not_installed("gert")

gor_lograd_repo <- function(namn = "app") {
  grund <- withr::local_tempdir(.local_envir = parent.frame())
  d <- file.path(grund, namn)
  dir.create(d)

  skriv_commit <- function(txt, msg) {
    writeLines(txt, file.path(d, "f.txt"))
    gert::git_add(".", repo = d)
    gert::git_commit(msg, author = "t <t@t.se>", committer = "t <t@t.se>", repo = d)
  }

  gert::git_init(d)
  skriv_commit(c("a"), "c1")
  skriv_commit(c("a", "b"), "c2")
  skriv_commit(c("a", "b", "c"), "c3")
  list(grund = grund, repo = namn, d = d)
}

test_that("github_backa_commit: utan commit ångrar bara senaste", {
  r <- gor_lograd_repo()
  logg_fore <- gert::git_log(max = 10, repo = r$d)

  resultat <- suppressMessages(
    github_backa_commit(r$repo, grundsokvag = r$grund, pusha = FALSE, forhandsgranska = FALSE)
  )
  expect_true(resultat)

  expect_identical(readLines(file.path(r$d, "f.txt")), c("a", "b"))
  logg_efter <- gert::git_log(max = 10, repo = r$d)
  expect_equal(nrow(logg_efter), nrow(logg_fore) + 1)
  # historiken skrivs inte om - de gamla commiterna finns kvar
  expect_true(all(logg_fore$commit %in% logg_efter$commit))
})

test_that("github_backa_commit: metod = 'aterstall_allt_hit' till en äldre commit", {
  r <- gor_lograd_repo()
  logg <- gert::git_log(max = 10, repo = r$d)
  c1 <- logg$commit[logg$message == "c1\n"]
  expect_length(c1, 1)

  resultat <- suppressMessages(
    github_backa_commit(r$repo, commit = c1, metod = "aterstall_allt_hit",
                       grundsokvag = r$grund, pusha = FALSE, forhandsgranska = FALSE)
  )
  expect_true(resultat)
  expect_identical(readLines(file.path(r$d, "f.txt")), "a")

  logg_efter <- gert::git_log(max = 10, repo = r$d)
  expect_equal(nrow(logg_efter), nrow(logg) + 1)
  expect_true(all(logg$commit %in% logg_efter$commit))
})

test_that("github_backa_commit: metod = 'angra_endast_denna' på en äldre commit utan krock", {
  r <- gor_lograd_repo()
  # g.txt rörs bara av c2 - att ångra c2 är då konfliktfritt oavsett c3.
  writeLines("g1", file.path(r$d, "g.txt"))
  gert::git_add(".", repo = r$d)
  c2 <- gert::git_commit("c2-g", author = "t <t@t.se>", committer = "t <t@t.se>", repo = r$d)
  writeLines(c("a", "b", "c", "d-c3"), file.path(r$d, "f.txt"))
  gert::git_add(".", repo = r$d)
  gert::git_commit("c3-f", author = "t <t@t.se>", committer = "t <t@t.se>", repo = r$d)

  resultat <- suppressMessages(
    github_backa_commit(r$repo, commit = c2, metod = "angra_endast_denna",
                       grundsokvag = r$grund, pusha = FALSE, forhandsgranska = FALSE)
  )
  expect_true(resultat)
  expect_false(file.exists(file.path(r$d, "g.txt")))
  expect_identical(readLines(file.path(r$d, "f.txt")), c("a", "b", "c", "d-c3"))
})

test_that("github_backa_commit: 'angra_endast_denna' som ger en krock lämnas åt github_los_konflikt()", {
  r <- gor_lograd_repo()
  logg <- gert::git_log(max = 10, repo = r$d)
  c2 <- logg$commit[logg$message == "c2\n"]

  resultat <- suppressMessages(
    github_backa_commit(r$repo, commit = c2, metod = "angra_endast_denna",
                       grundsokvag = r$grund, pusha = FALSE, forhandsgranska = FALSE)
  )
  expect_false(resultat)
  expect_equal(nrow(suppressWarnings(gert::git_conflicts(repo = r$d))), 1)

  # Konflikten går att lösa vidare med github_los_konflikt(). "Inkommande" är
  # här det ångrandet faktiskt skulle ge (motsatsen till "lokalt", som i det
  # här fallet råkar sammanfalla med nuvarande HEAD - se nästa test).
  klart <- suppressMessages(
    github_los_konflikt(r$repo, grundsokvag = r$grund, strategi = "behall_inkommande")
  )
  expect_true(klart)
  expect_equal(nrow(suppressWarnings(gert::git_conflicts(repo = r$d))), 0)
})

test_that("github_los_konflikt: 'behall_lokalt' som inte ger något netto avbryts rent", {
  r <- gor_lograd_repo()
  logg <- gert::git_log(max = 10, repo = r$d)
  c2 <- logg$commit[logg$message == "c2\n"]
  suppressMessages(
    github_backa_commit(r$repo, commit = c2, metod = "angra_endast_denna",
                       grundsokvag = r$grund, pusha = FALSE, forhandsgranska = FALSE)
  )

  # "Lokalt" under en revert = det ursprungliga (oångrade) innehållet, dvs
  # netto ingen ändring - git vägrar då en tom commit, så operationen ska
  # avbrytas rent i stället för att krascha.
  resultat <- suppressMessages(
    github_los_konflikt(r$repo, grundsokvag = r$grund, strategi = "behall_lokalt")
  )
  expect_false(resultat)
  expect_equal(nrow(suppressWarnings(gert::git_conflicts(repo = r$d))), 0)
  expect_identical(readLines(file.path(r$d, "f.txt")), c("a", "b", "c"))
})

test_that("github_backa_commit: okänd/ambiguös commit ger fel", {
  r <- gor_lograd_repo()
  expect_error(
    github_backa_commit(r$repo, commit = "ffffffffff", grundsokvag = r$grund,
                       pusha = FALSE, forhandsgranska = FALSE),
    "Hittar inte"
  )
})

test_that("github_backa_commit: ohanterade ändringar stoppar innan något görs", {
  r <- gor_lograd_repo()
  writeLines("ocommittad andring", file.path(r$d, "nyfil.txt"))
  expect_error(
    github_backa_commit(r$repo, grundsokvag = r$grund, pusha = FALSE, forhandsgranska = FALSE),
    "ohanterade"
  )
})

test_that("intern_backa_aterstall_allt: inget att göra om redan vid den commiten", {
  r <- gor_lograd_repo()
  logg <- gert::git_log(max = 10, repo = r$d)
  status <- suppressMessages(intern_backa_aterstall_allt(r$d, logg$commit[1]))
  expect_identical(status, 0L)
  expect_equal(nrow(gert::git_log(max = 10, repo = r$d)), nrow(logg))
})

test_that("intern_git_commit_filer: listar rätt filer för en commit mitt i historiken", {
  r <- gor_lograd_repo()
  logg <- gert::git_log(max = 10, repo = r$d)
  c2 <- logg$commit[logg$message == "c2\n"]
  filer <- intern_git_commit_filer(r$d, c2)
  expect_equal(filer$status, "M")
  expect_equal(filer$new, "f.txt")
})
