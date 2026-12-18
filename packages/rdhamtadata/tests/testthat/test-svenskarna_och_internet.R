# Tolkningen av tabellbilagan till Svenskarna och internet testas mot handbyggda celler (det som
# tidyxl::xlsx_cells() ger), så ingen Excelfil behövs.

soi_cell <- function(rad, kol, text = NA_character_, tal = NA_real_, format = NA_integer_) {
  tibble::tibble(flik = "Flik 1", row = as.integer(rad), col = as.integer(kol),
                 data_type = if (is.na(tal)) "character" else "numeric",
                 character = text, numeric = tal, local_format_id = as.integer(format))
}

# En tabell: rubrik, grupprubrik (KÖN), kolumnrubriker, basrader och två svarsrader. Kolumn 5 är helt 0.
soi_celler <- function() {
  dplyr::bind_rows(
    soi_cell(1, 1, "Bas: Alla internetanvändare\nHur ofta använder du internet?"),
    soi_cell(2, 1, "Cellinnehåll: Kolumnprocent"), soi_cell(2, 3, "KÖN:"),
    soi_cell(3, 2, "Totalt"), soi_cell(3, 3, "Man"), soi_cell(3, 4, "Kvinna"), soi_cell(3, 5, "Annat"),
    soi_cell(4, 1, "Antal oviktade intervjuer"), soi_cell(4, 2, tal = 100), soi_cell(4, 3, tal = 50),
    soi_cell(4, 4, tal = 50), soi_cell(4, 5, tal = 0),
    soi_cell(5, 1, "Antal viktade intervjuer"), soi_cell(5, 2, tal = 100), soi_cell(5, 3, tal = 52),
    soi_cell(5, 4, tal = 48), soi_cell(5, 5, tal = 0),
    soi_cell(6, 1, "Dagligen"), soi_cell(6, 2, tal = 0.5), soi_cell(6, 3, tal = 0.6, format = 1),
    soi_cell(6, 4, tal = 0.4, format = 2), soi_cell(6, 5, tal = 0),
    soi_cell(7, 1, "Netto: Ofta"), soi_cell(7, 2, tal = 0.9), soi_cell(7, 3, tal = 0.9),
    soi_cell(7, 4, tal = 0.9), soi_cell(7, 5, tal = 0)
  )
}

fargkod <- c("FFB1CF72", "FFF06B50")   # format 1 = grönt, 2 = rött
farg <- c("FFB1CF72" = "hogre", "FFF06B50" = "lagre")

test_that("celler tolkas till en lång tabell med bas, fråga, kön och signifikans", {
  res <- soi_tolka(soi_celler(), fargkod, farg)
  # tre redovisade kolumner (Totalt, Man, Kvinna) x två svarsrader + en ej redovisad kolumn x två rader
  expect_equal(nrow(res), 8)
  expect_equal(unique(res$bas), "Alla internetanvändare")
  expect_equal(unique(res$fraga), "Hur ofta använder du internet?")
  expect_equal(unique(res$matt), "andel")

  man <- res[res$rad == "Dagligen" & res$kon == "Man", ]
  expect_equal(man$varde, 0.6)
  expect_equal(man$signifikans, "hogre")
  # kön har blivit en egen variabel; redovisningsvariabeln för kön är "Totalt"
  expect_equal(man$grupp, "Totalt")
  expect_equal(man$n_oviktat, 50)
  expect_equal(man$n_viktat, 52)
  kvinna <- res[res$rad == "Dagligen" & res$kon == "Kvinna", ]
  expect_equal(kvinna$signifikans, "lagre")
  totalt <- res[res$rad == "Dagligen" & res$kon == "Totalt", ]
  expect_equal(totalt$signifikans, "ej_signifikant")
})

test_that("nettorader markeras, basrader blir kolumner och helt nollkolumner markeras som ej redovisade", {
  res <- soi_tolka(soi_celler(), fargkod, farg)
  expect_false("Antal oviktade intervjuer" %in% res$rad)
  expect_equal(unique(res$netto[res$rad == "Netto: Ofta"]), TRUE)
  expect_equal(unique(res$netto[res$rad == "Dagligen"]), FALSE)
  noll <- res[res$kon == "Annat", ]
  expect_true(all(noll$ej_redovisad))
  expect_true(all(is.na(noll$signifikans)))
  expect_false(any(res$ej_redovisad[res$kon != "Annat"]))
})

test_that("startrader och tabellnummer räknas från Cellinnehåll-raden", {
  celler <- soi_celler()
  expect_equal(soi_startrader(celler$row, celler$col, celler$character), 2L)
  # tabellen börjar på raden ovanför Cellinnehåll (rubrikraden), så rad 1 hör till tabell 1
  expect_equal(unique(soi_tabell_nr(celler$row, celler$col, celler$character)), 1L)
})

test_that("en saknad fil ger ett tydligt fel", {
  expect_error(hamta_svenskarna_och_internet_internetstiftelsen(fil = "finns_inte.xlsx"), "Filen finns inte")
})
