# Hjälp: skapa en tillfällig mapp med skript och en textfil
skapa_skriptmapp <- function(env = parent.frame()) {
  mapp <- withr::local_tempdir(.local_envir = env)
  skriv <- function(namn, rader) {
    sokvag <- file.path(mapp, namn)
    writeLines(rader, sokvag, useBytes = TRUE)
    sokvag
  }
  list(mapp = mapp, skriv = skriv)
}

test_that("schema_kor_textfil returnerar tomt resultat när filen saknas", {
  expect_message(
    res <- schema_kor_textfil(file.path(tempdir(), "finns_inte.txt")),
    "Ingen textfil"
  )
  expect_identical(
    res,
    list(fel = list(), ok = list(), antal_filer = 0, antal_ok = 0, antal_fel = 0)
  )
})

test_that("schema_kor_textfil kör ok-skript, fångar fel och skickar argv", {
  s <- skapa_skriptmapp()
  ok_skript    <- s$skriv("ok.R", "x <- 1")
  fel_skript   <- s$skriv("fel.R", 'stop("något gick fel")')
  argv_utdata  <- file.path(s$mapp, "argv.txt")
  argv_skript  <- s$skriv("argv.R", sprintf('writeLines(argv, "%s")', argv_utdata))
  txt <- s$skriv("grupp.txt", c(
    "# en kommentar",
    "",
    paste(ok_skript, "# kommentar efter sökvägen"),
    paste0("   ", fel_skript, "   "),
    paste(argv_skript, "alfa", "beta"),
    "   "
  ))
  logg <- file.path(s$mapp, "status.txt")

  res <- suppressMessages(schema_kor_textfil(txt, statuslogg = logg))

  expect_named(res, c("fel", "ok", "antal_filer", "antal_ok", "antal_fel"))
  expect_equal(res$antal_filer, 3L)
  expect_equal(res$antal_ok, 2L)
  expect_equal(res$antal_fel, 1L)

  expect_equal(res$fel[[1]]$filnamn, "fel.R")
  expect_equal(res$fel[[1]]$felmeddelande, "något gick fel")
  expect_equal(res$fel[[1]]$korningsmapp, "grupp.txt")
  expect_named(res$fel[[1]], c("filnamn", "sokvag", "kortid_sek", "felmeddelande", "korningsmapp"))

  expect_equal(vapply(res$ok, `[[`, "", "filnamn"), c("ok.R", "argv.R"))
  expect_named(res$ok[[1]], c("filnamn", "sokvag", "kortid_sek", "kortid_min", "korningsmapp"))
  expect_equal(res$ok[[1]]$kortid_min, res$ok[[1]]$kortid_sek / 60)

  expect_equal(readLines(argv_utdata), c("alfa", "beta"))

  loggrader <- readLines(logg)
  expect_length(loggrader, 6)
  expect_match(loggrader[1], "^\\d{4}-\\d{2}-\\d{2} \\d{2}:\\d{2}:\\d{2} \\| STARTAR \\[grupp.txt\\] ")
  expect_match(loggrader[2], "\\| KLAR \\[grupp.txt\\] ")
  expect_match(loggrader[4], "\\| FEL \\[grupp.txt\\] .*fel.R \\| något gick fel$")
})

test_that("schema_kor_textfil fungerar utan statuslogg och med tom fil", {
  s <- skapa_skriptmapp()
  txt <- s$skriv("tom.txt", c("# bara kommentar", ""))
  res <- suppressMessages(schema_kor_textfil(txt))
  expect_equal(res$antal_filer, 0L)
  expect_equal(res$ok, list())
  expect_equal(res$fel, list())
})

test_that("schema_kor_textfil låter en trasig statuslogg inte stoppa körningen", {
  s <- skapa_skriptmapp()
  ok_skript <- s$skriv("ok.R", "x <- 1")
  txt <- s$skriv("grupp.txt", ok_skript)
  res <- suppressMessages(
    schema_kor_textfil(txt, statuslogg = file.path(s$mapp, "saknad_mapp", "logg.txt"))
  )
  expect_equal(res$antal_ok, 1L)
})

test_that("schema_kor_grupp följer villkor och forcera", {
  s <- skapa_skriptmapp()
  ok_skript <- s$skriv("ok.R", "x <- 1")
  s$skriv("grupp_a.txt", ok_skript)

  # villkor
  expect_null(schema_kor_grupp("grupp_a", FALSE, s$mapp))
  expect_null(schema_kor_grupp("grupp_a", NA, s$mapp))
  res <- suppressMessages(schema_kor_grupp("grupp_a", TRUE, s$mapp))
  expect_equal(res$kord_grupp, "grupp_a")
  expect_equal(res$antal_ok, 1L)

  # forcera ignorerar villkoret, och andra grupper hoppas över
  res <- suppressMessages(schema_kor_grupp("grupp_a", FALSE, s$mapp, forcera = "grupp_a"))
  expect_equal(res$kord_grupp, "grupp_a")
  expect_null(schema_kor_grupp("grupp_a", TRUE, s$mapp, forcera = "grupp_b"))
  # tom forcera = vanligt villkor
  expect_null(schema_kor_grupp("grupp_a", FALSE, s$mapp, forcera = character(0)))
})

test_that("schema_kor_grupp hanterar sökväg med och utan avslutande snedstreck", {
  s <- skapa_skriptmapp()
  s$skriv("grupp_a.txt", s$skriv("ok.R", "x <- 1"))
  utan <- suppressMessages(schema_kor_grupp("grupp_a", TRUE, s$mapp))
  med  <- suppressMessages(schema_kor_grupp("grupp_a", TRUE, paste0(s$mapp, "/")))
  expect_equal(utan$antal_ok, 1L)
  expect_equal(med$antal_ok, 1L)
})

test_that("schema_sammanfatta summerar flera grupper och ignorerar NULL", {
  e1 <- list(filnamn = "a.R", korningsmapp = "g1.txt", felmeddelande = "x")
  o1 <- list(filnamn = "b.R", korningsmapp = "g1.txt")
  o2 <- list(filnamn = "c.R", korningsmapp = "g2.txt")
  g1 <- list(fel = list(e1), ok = list(o1), antal_filer = 2, kord_grupp = "g1")
  g2 <- list(fel = list(), ok = list(o2), antal_filer = 1, kord_grupp = "g2")

  s <- schema_sammanfatta(list(a = g1, b = NULL, c = g2))
  expect_named(s, c("alla_fel", "alla_ok", "korda_grupper", "antal_ok", "antal_fel", "antal_filer"))
  expect_equal(s$alla_fel, list(e1))
  expect_equal(s$alla_ok, list(o1, o2))
  expect_equal(s$korda_grupper, c("g1", "g2"))
  expect_equal(s$antal_ok, 2L)
  expect_equal(s$antal_fel, 1L)
  expect_equal(s$antal_filer, 3)

  tom <- schema_sammanfatta(list(NULL, NULL))
  expect_equal(tom$alla_fel, list())
  expect_equal(tom$alla_ok, list())
  expect_equal(tom$korda_grupper, character(0))
  expect_equal(tom$antal_filer, 0)
})

test_that("schema_formatera_lograd formaterar sekunder, minuter och fel", {
  ok <- list(filnamn = "a.R", sokvag = "g:/a.R", kortid_sek = 5, kortid_min = 5 / 60, korningsmapp = "g.txt")
  expect_equal(schema_formatera_lograd(ok), "\u2705 [g.txt] a.R (g:/a.R) - 5 sek")

  lang <- modifyList(ok, list(kortid_sek = 90, kortid_min = 1.5))
  expect_equal(schema_formatera_lograd(lang), "\u2705 [g.txt] a.R (g:/a.R) - 1.5 min")

  fel <- list(filnamn = "a.R", sokvag = "g:/a.R", kortid_sek = 2, felmeddelande = "boom", korningsmapp = "g.txt")
  expect_equal(schema_formatera_lograd(fel, ok = FALSE), "\u274c [g.txt] a.R (g:/a.R) - 2 sek: boom")
})

test_that("schema_skriv_statuslogg lägger till rader sist", {
  logg <- withr::local_tempfile()
  schema_skriv_statuslogg("första", logg)
  schema_skriv_statuslogg("andra", logg)
  rader <- readLines(logg)
  expect_length(rader, 2)
  expect_match(rader[1], " \\| första$")
  expect_match(rader[2], " \\| andra$")
})

test_that("schema_source hämtar URL:er med curl och kör dem; lokala filer som vanligt", {
  s <- skapa_skriptmapp()
  skript <- s$skriv("hamtad.R", 'url_kord <- TRUE')
  env <- new.env()
  schema_source(paste0("file://", skript), local = env)
  expect_true(env$url_kord)

  testthat::local_mocked_bindings(
    schema_hamta_url = function(url, mal) writeLines("fran_url <- TRUE", mal)
  )
  env2 <- new.env()
  schema_source("https://example.org/skript.R", local = env2)
  expect_true(env2$fran_url)

  env3 <- new.env()
  schema_source(skript, local = env3)
  expect_true(env3$url_kord)
})

test_that("schema_source ger tydligt fel när nedladdningen misslyckas", {
  testthat::local_mocked_bindings(
    schema_hamta_url = function(url, mal) stop("SSL connect error")
  )
  expect_error(schema_source("https://example.org/x.R"), "Kunde inte h.mta https://example.org/x.R: SSL connect error")
})

test_that("schema_kor_textfil: URL-rader och source() i skriptet klarar URL:er", {
  s <- skapa_skriptmapp()
  inre <- s$skriv("inre.R", 'inre_kord <- TRUE')
  utdata <- file.path(s$mapp, "ut.txt")
  # Skriptet anropar source() mot en URL (mockad) och skriver ut resultatet
  yttre <- s$skriv("yttre.R", c(
    'source("https://example.org/inre.R", local = TRUE)',
    sprintf('writeLines(as.character(exists("inre_kord")), "%s")', utdata)
  ))
  txt <- s$skriv("grupp.txt", c("https://example.org/yttre.R"))

  testthat::local_mocked_bindings(
    schema_hamta_url = function(url, mal) {
      file.copy(if (grepl("inre", url)) inre else yttre, mal, overwrite = TRUE)
    }
  )
  res <- suppressMessages(schema_kor_textfil(txt))
  expect_equal(res$antal_ok, 1)
  expect_equal(res$antal_fel, 0)
  expect_equal(readLines(utdata), "TRUE")
})
