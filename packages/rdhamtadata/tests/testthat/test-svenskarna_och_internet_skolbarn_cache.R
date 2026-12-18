# Skolbarnen 2018, Eleverna 2014 (flera diagram per flik) och den lokala filcachen. Läsarna testas
# mot handbyggda celltabeller (tidyxl::xlsx_cells() mockas), cachen mot mockade nedladdningar.

celler <- function(...) {
  rader <- list(...)  # varje rad: list(flik, row, col, värde)
  tibble::tibble(
    sheet = vapply(rader, \(r) r[[1]], ""),
    row = vapply(rader, \(r) as.integer(r[[2]]), 1L),
    col = vapply(rader, \(r) as.integer(r[[3]]), 1L),
    data_type = vapply(rader, \(r) if (is.character(r[[4]])) "character" else "numeric", ""),
    character = vapply(rader, \(r) if (is.character(r[[4]])) r[[4]] else NA_character_, ""),
    numeric = vapply(rader, \(r) if (is.character(r[[4]])) NA_real_ else r[[4]], 1)
  )
}

skolbarn_celler <- function() {
  f <- "Allmänt"
  celler(
    list(f, 1, 3, "Elevålder 2018"),
    list(f, 2, 3, "Mellanstadiet"), list(f, 2, 6, "Total"),
    list(f, 3, 3, "Pojkar"), list(f, 3, 4, "Flickor"), list(f, 3, 5, "Total"),
    list(f, 3, 6, "Pojkar"), list(f, 3, 7, "Flickor"), list(f, 3, 8, "Total"),
    list(f, 4, 1, "Antal"), list(f, 4, 3, 46), list(f, 4, 4, 45), list(f, 4, 5, 91),
    list(f, 4, 6, 200), list(f, 4, 7, 256), list(f, 4, 8, 456),
    list(f, 5, 1, "Använder du internet?"), list(f, 5, 2, "Ja"),
    list(f, 5, 3, 1), list(f, 5, 4, 0.8), list(f, 5, 5, 0.9),
    list(f, 5, 6, 1), list(f, 5, 7, 0.9), list(f, 5, 8, 0.95),
    # "Nej" med tomma celler (= 0) för pojkarna
    list(f, 6, 2, "Nej"), list(f, 6, 3, ""), list(f, 6, 4, 0.2), list(f, 6, 5, 0.1),
    list(f, 6, 6, ""), list(f, 6, 7, 0.1), list(f, 6, 8, 0.05),
    list(f, 7, 1, "Hur ofta?"), list(f, 7, 2, "Dagligen"),
    list(f, 7, 3, 0.5), list(f, 7, 4, 0.5), list(f, 7, 5, 0.5),
    list(f, 7, 6, 0.4), list(f, 7, 7, 0.4), list(f, 7, 8, 0.4)
  )
}

test_that("intern_soi_las_skolbarn() läser elevålder x kön, tomma celler som 0 och antal intervjuade", {
  testthat::local_mocked_bindings(xlsx_cells = \(...) skolbarn_celler(), .package = "tidyxl")
  d <- intern_soi_las_skolbarn("x.xlsx")

  expect_equal(nrow(d), 3 * 6)  # tre svarsrader x sex kolumner
  expect_setequal(d$fraga, c("Använder du internet?", "Hur ofta?"))
  expect_equal(max(d$tabell_nr), 2L)
  expect_equal(min(d$tabell_nr), 1L)  # "Antal"-raden räknas inte som en fråga

  nej_pojkar <- d[d$rad == "Nej" & d$kon == "Man" & d$kolumn == "Mellanstadiet", ]
  expect_equal(nej_pojkar$varde, 0)
  expect_equal(nej_pojkar$grupp, "ELEVÅLDER")

  total <- d[d$rad == "Ja" & d$kolumn == "Totalt" & d$kon == "Kvinna", ]
  expect_equal(total$varde, 0.9)
  expect_equal(total$grupp, "Totalt")
  expect_equal(total$n_oviktat, 256)
  expect_true(all(d$matt == "andel"))
})

test_that("Skolbarnen känns igen i den generella läsaren", {
  testthat::local_mocked_bindings(xlsx_cells = \(...) skolbarn_celler(), .package = "tidyxl")
  testthat::local_mocked_bindings(
    intern_soi_las_novus = \(f) intern_soi_tom_tabellbilaga()[0, -(1:3)],
    intern_soi_las_korstabell = \(f) intern_soi_tom_tabellbilaga()[0, -(1:3)],
    intern_soi_las_publiceringstabell = \(f) intern_soi_tom_tabellbilaga()[0, -(1:3)],
    intern_soi_las_portaltabell = \(f) intern_soi_tom_tabellbilaga()[0, -(1:3)],
    intern_soi_las_tabeller_2015 = \(f) intern_soi_tom_tabellbilaga()[0, -(1:3)]
  )
  d <- intern_soi_las_tabellbilaga("skolbarnen.xlsx", rapport = "Skolbarnen", ar = 2018L)
  expect_gt(nrow(d), 0)
  expect_equal(unique(d$ar), 2018L)
})

test_that("intern_soi_dela_diagramblock() delar på Nummer-rader och tabeller bredvid varandra", {
  c <- tibble::tribble(
    ~row, ~col, ~data_type, ~text,
    1, 1, "character", "Nummer", 1, 2, "character", "4.6",
    2, 1, "character", "Rubrik", 2, 2, "character", "Första",
    10, 1, "character", "Nummer", 10, 3, "character", "7.1", 10, 13, "character", "7.2",
    11, 2, "character", "Etikett", 11, 3, "numeric", "5", 11, 13, "numeric", "6"
  )
  block <- intern_soi_dela_diagramblock(c)
  expect_length(block, 3)
  expect_equal(max(block[[1]]$row), 2)
  # Tabellerna bredvid varandra delar etikettkolumnen (kol 2) men inte varandras kolumner
  expect_true(all(block[[2]]$col < 13))
  expect_true(all(block[[3]]$col >= 13 | block[[3]]$col <= 2))
  expect_true(2 %in% block[[3]]$col)
  # Utan Nummer-rad blir allt ett block
  expect_length(intern_soi_dela_diagramblock(c[c$text != "Nummer", ]), 1)
})

# ---- Cache ----

rubr <- function(etag = "A", lm = "mon", storlek = "10") list(etag = etag, last_modified = lm, storlek = storlek)

test_that("soi_samma_fil() jämför ETag, annars senast ändrad + storlek", {
  l <- tibble::tibble(etag = "A", last_modified = "x", storlek = "10")
  expect_true(soi_samma_fil(l, rubr("A", "annat", "99")))      # ETag väger tyngst
  expect_false(soi_samma_fil(l, rubr("B")))
  l2 <- tibble::tibble(etag = NA_character_, last_modified = "x", storlek = "10")
  expect_true(soi_samma_fil(l2, rubr(NA_character_, "x", "10")))
  expect_false(soi_samma_fil(l2, rubr(NA_character_, "y", "10")))
  expect_false(soi_samma_fil(l2, rubr(NA_character_, "x", "11")))
  expect_true(soi_samma_fil(l2, rubr(NA_character_, NA_character_, NA_character_)))  # inget att jämföra
})

test_that("soi_hamta_fil() cachar: hämtar en gång, kontrollerar sedan bara med HEAD", {
  mapp <- withr::local_tempdir()
  fil <- file.path(mapp, "a.xlsx")
  nedladdningar <- 0
  testthat::local_mocked_bindings(
    soi_ladda_ner_till = \(url, fil) { nedladdningar <<- nedladdningar + 1; writeBin(charToRaw("PK-data"), fil); rubr("A") },
    soi_fjarrinfo = \(url) rubr("A")
  )
  expect_equal(soi_hamta_fil("https://x/a.xlsx", fil), fil)
  expect_equal(nedladdningar, 1)
  expect_equal(soi_las_filinfo(mapp)$kalla, "original")

  soi_hamta_fil("https://x/a.xlsx", fil)            # oförändrad -> ingen ny nedladdning
  expect_equal(nedladdningar, 1)

  testthat::local_mocked_bindings(soi_fjarrinfo = \(url) rubr("B"))
  soi_hamta_fil("https://x/a.xlsx", fil)            # ändrad hos servern -> ny nedladdning
  expect_equal(nedladdningar, 2)

  soi_hamta_fil("https://x/a.xlsx", fil, kontrollera_uppdatering = FALSE)
  expect_equal(nedladdningar, 2)
  soi_hamta_fil("https://x/a.xlsx", fil, ladda_ner_igen = TRUE)
  expect_equal(nedladdningar, 3)
})

test_that("soi_hamta_fil() använder lokal fil utan nät, och lagda-för-hand-filer och Wayback-kopior kontrolleras inte", {
  mapp <- withr::local_tempdir()
  hand <- file.path(mapp, "hand.xlsx")
  writeBin(charToRaw("PK"), hand)
  testthat::local_mocked_bindings(
    soi_ladda_ner_till = \(url, fil) stop("ska inte hämta"),
    soi_fjarrinfo = \(url) stop("ska inte fråga")
  )
  expect_equal(soi_hamta_fil("https://x/hand.xlsx", hand), hand)  # ingen loggpost

  wb <- file.path(mapp, "wb.xlsx")
  writeBin(charToRaw("PK"), wb)
  soi_spara_filinfo(mapp, tibble::tibble(filnamn = "wb.xlsx", url = "u", kalla = "wayback",
                                         etag = NA_character_, last_modified = NA_character_,
                                         storlek = NA_character_, hamtad = Sys.time()))
  expect_equal(soi_hamta_fil("https://x/wb.xlsx", wb), wb)

  orig <- file.path(mapp, "orig.xlsx")
  writeBin(charToRaw("PK"), orig)
  soi_spara_filinfo(mapp, tibble::tibble(filnamn = "orig.xlsx", url = "u", kalla = "original",
                                         etag = "A", last_modified = NA_character_,
                                         storlek = NA_character_, hamtad = Sys.time()))
  testthat::local_mocked_bindings(soi_fjarrinfo = \(url) NULL)    # servern svarar inte
  expect_equal(soi_hamta_fil("https://x/orig.xlsx", orig), orig)
})

test_that("soi_hamta_fil() faller tillbaka på reserv-URL och ger NA om inget fungerar", {
  mapp <- withr::local_tempdir()
  fil <- file.path(mapp, "d.xlsx")
  testthat::local_mocked_bindings(
    soi_ladda_ner_till = \(url, fil) {
      if (grepl("archive", url)) { writeBin(charToRaw("PK"), fil); rubr() } else NULL
    }
  )
  expect_equal(soi_hamta_fil("https://x/d.xlsx", fil, reserv_url = "https://web.archive.org/x", validera_xlsx = TRUE), fil)
  expect_equal(soi_las_filinfo(mapp)$kalla, "wayback")

  testthat::local_mocked_bindings(soi_ladda_ner_till = \(url, fil) NULL)
  expect_true(is.na(soi_hamta_fil("https://x/e.xlsx", file.path(mapp, "e.xlsx"), reserv_url = "https://y")))
})
