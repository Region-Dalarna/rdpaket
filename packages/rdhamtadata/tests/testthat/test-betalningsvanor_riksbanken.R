# hamta_betalningsvanor_riksbanken(): tolkningen testas mot små handbyggda "rådata" (en rad per Excel-cell),
# sidläsningen mot en påhittad HTML-sida. Inget nätverk eller Excel behövs.

rad_celler <- function(...) {
  # ... = list(rad, kolumn, cell)
  d <- purrr::map(list(...), \(x) tibble::tibble(rad = x[[1]], kolumn = x[[2]], cell = x[[3]]))
  purrr::list_rbind(d)
}

# Format A: ett frågeblock, fråge-id i kolumn 1 på varje rad, "Antal intervjuer" och "Viktad bas" i kolumn 2
format_a_celler <- function() {
  rader <- list(
    list(1, 2, "Vilka betalsätt har du använt?"),
    list(2, 3, "Kön"),
    list(3, 3, "Man"), list(3, 4, "Kvinna"),
    list(4, 2, "Antal intervjuer"), list(4, 3, "100"), list(4, 4, "120"),
    list(5, 2, "Viktad bas"), list(5, 3, "98,5"), list(5, 4, "121,5"),
    list(6, 2, "Kontanter"), list(6, 3, "80,5"), list(6, 4, "70"),
    list(7, 2, "Swish"), list(7, 3, "90"), list(7, 4, "95")
  )
  d <- purrr::map(rader, \(x) tibble::tibble(rad = x[[1]], kolumn = x[[2]], cell = x[[3]])) |> purrr::list_rbind()
  fraga_id <- tibble::tibble(rad = 1:7, kolumn = 1L, cell = "vbc")
  dplyr::bind_rows(d, fraga_id) |> dplyr::mutate(kolumn = as.integer(kolumn))
}

# Format B (SPSS): tre rubrikrader (gruppvariabel, grupp, mått) följda av datarader med fråga/svar i kolumn 1-2
format_b_celler <- function() {
  rader <- list(
    list(1, 3, "Kön"),
    list(2, 3, "Man"), list(2, 5, "Kvinna"),
    list(3, 3, "Antal"), list(3, 4, "Procent"), list(3, 5, "Antal"), list(3, 6, "Procent"),
    list(4, 1, "Har du kontanter?"), list(4, 2, "Total"),
    list(4, 3, "200"), list(4, 4, "100"), list(4, 5, "220"), list(4, 6, "100"),
    list(5, 2, "Ja"), list(5, 3, "120"), list(5, 4, "60"), list(5, 5, "110"), list(5, 6, "50"),
    list(6, 2, "Nej"), list(6, 3, "80"), list(6, 4, "40"), list(6, 5, "110"), list(6, 6, "50")
  )
  purrr::map(rader, \(x) tibble::tibble(rad = as.integer(x[[1]]), kolumn = as.integer(x[[2]]), cell = x[[3]])) |>
    purrr::list_rbind()
}

test_that("format A tolkas: bas, viktad bas, grupper och andelar med decimalkomma", {
  res <- betalningsvanor_tolka_flik(format_a_celler(), 2025L, "Tabeller", tyst = TRUE)
  expect_equal(nrow(res), 4)
  expect_setequal(unique(res$format), "A")
  expect_equal(unique(res$fraga_id), "vbc")
  expect_equal(unique(res$fraga), "Vilka betalsätt har du använt?")
  expect_equal(unique(res$gruppvariabel), "Kön")
  kontanter_man <- res[res$svar == "Kontanter" & res$grupp == "Man", ]
  expect_equal(kontanter_man$andel, 80.5)
  expect_equal(kontanter_man$bas, 100)
  expect_equal(kontanter_man$viktad_bas, 98.5)
  expect_true(all(is.na(res$antal)))
})

test_that("format B tolkas: andel och antal per svar och grupp, Total-raden blir bas", {
  res <- betalningsvanor_tolka_flik(format_b_celler(), 2020L, "Kön", tyst = TRUE)
  expect_equal(nrow(res), 4)
  expect_setequal(unique(res$format), "B")
  ja_man <- res[res$svar == "Ja" & res$grupp == "Man", ]
  expect_equal(ja_man$andel, 60)
  expect_equal(ja_man$antal, 120)
  expect_equal(ja_man$bas, 200)
  expect_equal(unique(res$gruppvariabel), "Kön")
  expect_false("Total" %in% res$svar)
})

test_that("format B: raden Totalt (2020) blir bas och inte ett svarsalternativ, även utan antalskolumn", {
  # bara procentkolumn, som i 2020 års fil
  rader <- list(
    list(1, 3, "Kön"), list(2, 3, "Man"), list(2, 4, "Kvinna"), list(3, 3, "Procent"), list(3, 4, "Procent"),
    list(4, 1, "Har du kontanter?"), list(4, 2, "Ja"), list(4, 3, "60"), list(4, 4, "50"),
    list(5, 2, "Nej"), list(5, 3, "40"), list(5, 4, "50"),
    list(6, 2, "Totalt"), list(6, 3, "442"), list(6, 4, "458"),
    list(7, 3, "-")
  )
  celler <- purrr::map(rader, \(x) tibble::tibble(rad = as.integer(x[[1]]), kolumn = as.integer(x[[2]]), cell = x[[3]])) |>
    purrr::list_rbind()
  res <- betalningsvanor_tolka_flik(celler, 2020L, "Kön", tyst = TRUE)
  expect_false("Totalt" %in% res$svar)
  expect_equal(res$bas[res$svar == "Ja" & res$grupp == "Man"], 442)
  expect_equal(res$bas[res$svar == "Nej" & res$grupp == "Kvinna"], 458)
})

# Format C (2023): tre rubrikrader, sedan block med frågetext i kolumn 1, svar i kolumn 2 och basrader sist
format_c_celler <- function() {
  rader <- list(
    list(3, 3, "Total"), list(3, 5, "Ange ditt kön:"),
    list(4, 3, "Total"), list(4, 5, "Man"), list(4, 7, "Kvinna"),
    list(5, 3, "Count"), list(5, 4, "%"), list(5, 5, "Count"), list(5, 6, "%"), list(5, 7, "Count"), list(5, 8, "%"),
    list(6, 1, "Vilka betalsätt har du?"), list(6, 2, "Kontanter"),
    list(6, 3, "1000"), list(6, 4, "0,5"), list(6, 5, "600"), list(6, 6, "0,6"), list(6, 7, "400"), list(6, 8, "0,4"),
    list(7, 2, "Swish"),
    list(7, 3, "1800"), list(7, 4, "0,9"), list(7, 5, "900"), list(7, 6, "0,9"), list(7, 7, "900"), list(7, 8, "0,9"),
    list(8, 2, "Weighted base"), list(8, 3, "2000"), list(8, 4, "2000"), list(8, 5, "1000"), list(8, 6, "1000"),
    list(8, 7, "1000"), list(8, 8, "1000"),
    list(9, 2, "Unweighted base"), list(9, 3, "2050"), list(9, 4, "2050"), list(9, 5, "1030"), list(9, 6, "1030"),
    list(9, 7, "1020"), list(9, 8, "1020"),
    list(10, 1, "Skulle du klara dig utan kontanter?"), list(10, 2, "Ja"),
    list(10, 3, "800"), list(10, 4, "0,4"), list(10, 5, "400"), list(10, 6, "0,4"), list(10, 7, "400"), list(10, 8, "0,4"),
    list(11, 2, "Weighted base"), list(11, 3, "2000"), list(11, 5, "1000"), list(11, 7, "1000"),
    list(12, 2, "Unweighted base"), list(12, 3, "2050"), list(12, 5, "1030"), list(12, 7, "1020")
  )
  purrr::map(rader, \(x) tibble::tibble(rad = as.integer(x[[1]]), kolumn = as.integer(x[[2]]), cell = x[[3]])) |>
    purrr::list_rbind()
}

test_that("format C tolkas: viktat antal, andel i procent, baser per fråga och grupper från rubrikraderna", {
  res <- betalningsvanor_tolka_flik(format_c_celler(), 2023L, "Sheet 1", tyst = TRUE)
  expect_setequal(unique(res$format), "C")
  expect_equal(nrow(res), 3 * 3)   # tre svarsrader (Kontanter, Swish, Ja) x tre grupper (Total, Man, Kvinna)
  expect_false(any(res$svar %in% c("Weighted base", "Unweighted base")))
  man <- res[res$svar == "Kontanter" & res$grupp == "Man", ]
  expect_equal(man$andel, 60)          # 0,6 -> 60 procent
  expect_equal(man$antal, 600)
  expect_equal(man$bas, 1030)
  expect_equal(man$viktad_bas, 1000)
  expect_equal(man$gruppvariabel, "Ange ditt kön:")
  expect_equal(unique(res$gruppvariabel[res$grupp == "Total"]), "Total")
  # varje fråga får sina egna baser
  expect_equal(res$fraga[res$svar == "Ja"], rep("Skulle du klara dig utan kontanter?", 3))
  expect_equal(unique(res$bas[res$svar == "Swish" & res$grupp == "Total"]), 2050)
})

test_that("flikar utan tolkbart innehåll ger en varning och hoppas över, innehållsförteckning ignoreras", {
  ra <- dplyr::bind_rows(
    dplyr::mutate(format_a_celler(), ar = 2025L, flik_nr = 2L, flik = "Tabeller"),
    tibble::tibble(ar = 2025L, flik_nr = 1L, flik = "Innehållsförteckning", rad = 1L, kolumn = 1L, cell = "Innehåll"),
    tibble::tibble(ar = 2030L, flik_nr = 1L, flik = "Sheet 1", rad = 1L, kolumn = 1L, cell = "okänt format")
  ) |>
    dplyr::mutate(underlag = "ordinarie")
  expect_warning(res <- betalningsvanor_tolka(ra, "innehåll|förklaring|tidsjämförelse", tyst = TRUE), "2030 / Sheet 1")
  expect_setequal(res$ar, 2025L)
  expect_equal(unique(res$underlag), "ordinarie")
  expect_equal(nrow(res), 4)
})

test_that("fillänkar hittas på sidan, relativa länkar får sidans adress och årtalet läses ur filnamnet", {
  html <- paste0(
    '<html><body>',
    '<a href="/globalassets/x/sifferunderlag-svenska-folkets-betalningsvanor-2025.xlsx">2025</a>',
    '<a href="https://www.riksbank.se/globalassets/y/svenska-folkets-betalningsvanor-2018.xlsx">2018</a>',
    '<a href="/annat/dokument.pdf">pdf</a></body></html>'
  )
  testthat::local_mocked_bindings(betalningsvanor_hamta_sida = function(sida_url) html)
  res <- betalningsvanor_hitta_filer("https://www.riksbank.se/sv/statistik/betalningsvanor/")
  expect_equal(res$ar, c(2018L, 2025L))
  expect_equal(res$underlag, c("ordinarie", "ordinarie"))
  expect_true(all(startsWith(res$url, "https://www.riksbank.se/")))
})

test_that("kan inte sidan läsas används reservlistan med en varning", {
  testthat::local_mocked_bindings(betalningsvanor_hamta_sida = function(sida_url) stop("nere"))
  expect_warning(res <- betalningsvanor_hitta_filer("https://www.riksbank.se/sv/statistik/betalningsvanor/"),
                 "reservlistan")
  expect_equal(res$ar, c(2018L, 2018L, 2020L, 2022L, 2023L, 2025L))
  expect_equal(res$underlag[res$ar == 2018], c("glesbygd", "ordinarie"))
})

test_that("glesbygdsfilen för 2018 hittas som eget underlag med rätt årtal", {
  html <- paste0(
    '<a href="/g/2018/sifferunderlag-svenska-folkets-betalningsvanor-2018-glesbygd.xlsx">g</a>',
    '<a href="/g/2018/svenska-folkets-betalningsvanor-2018.xlsx">o</a>'
  )
  testthat::local_mocked_bindings(betalningsvanor_hamta_sida = function(sida_url) html)
  res <- betalningsvanor_hitta_filer("https://www.riksbank.se/sv/statistik/betalningsvanor/")
  expect_equal(res$ar, c(2018L, 2018L))
  expect_setequal(res$underlag, c("glesbygd", "ordinarie"))
})

test_that("ar som inte finns ger en varning, och inga filer ger fel", {
  testthat::local_mocked_bindings(
    betalningsvanor_hitta_filer = function(...) tibble::tibble(url = "https://x/y-2025.xlsx", ar = 2025L)
  )
  expect_error(suppressWarnings(hamta_betalningsvanor_riksbanken(ar = 1999, tyst = TRUE)), "Inga filer")
  expect_warning(try(hamta_betalningsvanor_riksbanken(ar = 1999, tyst = TRUE), silent = TRUE), "1999")
})
