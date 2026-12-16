# diag_varsel_lan_af() mot påhittad data (rdhamtadata::hamta_varsel_lan_af() mockas, inget nätverk).
# 17 månader (2025-01 till 2026-05), SNI 2007 t.o.m. 2025-12 och SNI 2025 från 2026-01, län 01 och 20,
# "Ingen uppgift" (99) och Riket (00). Antal = månadsnummer (1..17) gånger en faktor per län/bransch,
# så att alla summor går att räkna ut för hand.
gor_varsel <- function() {
  manader <- seq(as.Date("2025-01-01"), by = "month", length.out = 17)
  rader <- expand.grid(
    manad = manader,
    lan = c("01", "20", "99"),
    bransch = c("A", "J", "K"),
    stringsAsFactors = FALSE
  )
  rader$mnr <- match(rader$manad, manader)
  rader$sni_version <- ifelse(rader$manad >= as.Date("2026-01-01"), "SNI 2025", "SNI 2007")
  # SNI 2007 har A och J, SNI 2025 har A och K
  rader <- rader[(rader$sni_version == "SNI 2007" & rader$bransch %in% c("A", "J")) |
                   (rader$sni_version == "SNI 2025" & rader$bransch %in% c("A", "K")), ]
  faktor <- c("01" = 10, "20" = 1, "99" = 0.5)[rader$lan]
  bfak <- c(A = 1, J = 2, K = 3)[rader$bransch]
  df <- tibble::tibble(
    ar = as.integer(format(rader$manad, "%Y")),
    manad = rader$manad,
    period = format(rader$manad, "%Y-%m"),
    regionkod = rader$lan,
    region = c("01" = "Stockholms län", "20" = "Dalarnas län", "99" = "Ingen uppgift")[rader$lan],
    sni_version = rader$sni_version,
    sni_kod = rader$bransch,
    bransch = c(A = "Jordbruk", J = "Information (SNI 2007)", K = "Telekom (SNI 2025)")[rader$bransch],
    antal = as.integer(rader$mnr * faktor * bfak * 2)   # *2 så att 0,5 ger heltal
  )
  riket <- df |>
    dplyr::group_by(ar, manad, period, sni_version, sni_kod, bransch) |>
    dplyr::summarise(antal = sum(antal), .groups = "drop") |>
    dplyr::mutate(regionkod = "00", region = "Riket")
  dplyr::bind_rows(df, riket[, names(df)])
}

mocka_varsel <- function(env = parent.frame()) {
  testthat::local_mocked_bindings(
    hamta_varsel_lan_af = function(...) gor_varsel(),
    .package = "rdhamtadata", .env = env
  )
}

# Sysselsatta (nämnare): Stockholm 2 000 000 och Dalarna 100 000, åren 2024 och 2025 (inget 2026)
mocka_sysselsatta <- function(env = parent.frame()) {
  testthat::local_mocked_bindings(
    hamta_sysselsatta_lan_ar_scb = function(...) {
      tibble::tibble(
        ar = rep(c(2024L, 2025L), each = 2),
        regionkod = rep(c("01", "20"), 2),
        region = rep(c("Stockholms län", "Dalarnas län"), 2),
        sysselsatta = c(1900000L, 95000L, 2000000L, 100000L),
        kalla = "RAMS"
      )
    },
    .package = "rdhamtadata", .env = env
  )
}

# Arbetsförmedlingens egen branschindelning som standard i testerna (de flesta tester räknar på den);
# Region Dalarnas indelning testas för sig längre ned.
bygg <- function(branschindelning = "af", ...) {
  diag_varsel_lan_af(skriv_diagramfil = FALSE, branschindelning = branschindelning, ...)
}

mocka_branschnyckel <- function(env = parent.frame()) {
  testthat::local_mocked_bindings(
    intern_hamta_branschnyckel = function() {
      data.frame(Br15kod = c("A", "J", "0"), Bransch = c("Jord- och skogsbruk", "IT och kommunikation", "Okänt"))
    },
    .env = env
  )
}

test_that("standard ger alla fem diagram med förväntade namn", {
  mocka_varsel()
  res <- bygg()
  expect_named(res, c("varsel_lan_2026-05", "varsel_lan_12man_2026-05", "varsel_tidsserie_dalarna",
                      "varsel_bransch_dalarna_2026-05", "varsel_bransch_dalarna_12man_2026-05"))
  expect_true(all(vapply(res, inherits, logical(1), "ggplot")))
})

test_that("diagram väljer vilka som skapas", {
  mocka_varsel()
  expect_named(bygg(diagram = "tidsserie"), "varsel_tidsserie_dalarna")
  expect_named(bygg(diagram = c("lan_manad", "bransch_manad")),
               c("varsel_lan_2026-05", "varsel_bransch_dalarna_2026-05"))
  expect_error(bygg(diagram = "finns_inte"))
})

test_that("länsjämförelse för en månad: summerat över näringsgrenar, utan Riket och Ingen uppgift, valt län markerat", {
  mocka_varsel()
  res <- bygg(diagram = "lan_manad", region_vekt = "20")
  d <- res[[1]]$data
  expect_setequal(as.character(d$lan), c("Stockholm", "Dalarna"))
  # maj 2026 = månad 17, SNI 2025 (A och K): Dalarna 17*1*(1+3)*2, Stockholm 17*10*(1+3)*2
  expect_equal(d$total[d$lan == "Dalarna"], 17 * 1 * 4 * 2)
  expect_equal(d$total[d$lan == "Stockholm"], 17 * 10 * 4 * 2)
  expect_equal(as.character(d$markering[d$lan == "Dalarna"]), "Valt län")
  expect_equal(as.character(d$markering[d$lan == "Stockholm"]), "Övriga län")
})

test_that("tid_koder väljer månad: 2026-02, 202602 och senaste; fel månad ger fel", {
  mocka_varsel()
  expect_named(bygg(diagram = "lan_manad", tid_koder = "2026-02"), "varsel_lan_2026-02")
  expect_named(bygg(diagram = "lan_manad", tid_koder = "202602"), "varsel_lan_2026-02")
  expect_named(bygg(diagram = "lan_manad", tid_koder = "9999"), "varsel_lan_2026-05")
  d <- bygg(diagram = "lan_manad", tid_koder = "2026-02")[[1]]$data
  expect_equal(d$total[d$lan == "Dalarna"], 14 * 1 * 4 * 2)
  expect_error(bygg(diagram = "lan_manad", tid_koder = "2030-01"), "finns inte i datat")
  expect_error(bygg(diagram = "lan_manad", tid_koder = "maj"), "Kan inte tolka")
})

test_that("tolvmånaders länsjämförelse summerar exakt tolv månader till och med vald månad", {
  mocka_varsel()
  res <- bygg(diagram = "lan_12manader", region_vekt = "20")
  d <- res[[1]]$data
  # 2025-06 .. 2026-05 = månad 6..17. 2025-06..2025-12 är A+J (1+2), 2026-01..2026-05 är A+K (1+3)
  forvantat <- (sum(6:12) * 3 + sum(13:17) * 4) * 1 * 2
  expect_equal(d$total[d$lan == "Dalarna"], forvantat)
})

test_that("tidsserien har en punkt per månad och börjar vid tidsserie_fran", {
  mocka_varsel()
  d <- bygg(diagram = "tidsserie")[[1]]$data
  expect_equal(nrow(d), 17)
  d2 <- bygg(diagram = "tidsserie", tidsserie_fran = "2025-07")[[1]]$data
  expect_equal(nrow(d2), 11)
  expect_equal(as.character(d2$manad_ar[1]), "jul 2025")
  # Dalarna maj 2026: (1+3)*17*2
  expect_equal(d$total[nrow(d)], 17 * 4 * 2)
})

test_that("riket (00) fungerar som region och ger rätt namn", {
  mocka_varsel()
  res <- bygg(diagram = c("tidsserie", "bransch_manad"), region_vekt = "00")
  expect_named(res, c("varsel_tidsserie_riket", "varsel_bransch_riket_2026-05"))
  expect_match(res[[1]]$labels$title, "i riket$")
})

test_that("flera regioner ger ett tidsserie- och näringsgrensdiagram per region", {
  mocka_varsel()
  res <- bygg(diagram = c("tidsserie", "bransch_manad"), region_vekt = c("20", "01"))
  expect_equal(length(res), 4)
  expect_true(all(c("varsel_tidsserie_dalarna", "varsel_tidsserie_stockholm") %in% names(res)))
})

test_that("näringsgrensdiagrammet för en månad summerar rätt per näringsgren", {
  mocka_varsel()
  d <- bygg(diagram = "bransch_manad")[[1]]$data
  expect_setequal(as.character(d$bransch_etikett), c("Jordbruk", "Telekom (SNI 2025)"))
  expect_equal(d$total[d$bransch_etikett == "Jordbruk"], 17 * 1 * 2)
  expect_equal(d$total[d$bransch_etikett == "Telekom (SNI 2025)"], 17 * 3 * 2)
})

test_that("näringsgrenar för tolv månader använder bara månader med samma SNI som den senaste", {
  mocka_varsel()
  res <- bygg(diagram = "bransch_12manader")
  d <- res[[1]]$data
  # bara 2026-01..2026-05 (månad 13..17), inte de sju månaderna 2025-06..2025-12 med SNI 2007
  expect_equal(d$total[d$bransch_etikett == "Jordbruk"], sum(13:17) * 1 * 2)
  expect_false(any(grepl("SNI 2007", d$bransch_etikett)))
  expect_match(res[[1]]$labels$caption, "Endast 5 månader")
  expect_match(res[[1]]$labels$title, "5 månader till och med maj 2026")
})

test_that("okänd regionkod ger fel", {
  mocka_varsel()
  expect_error(bygg(region_vekt = "77"), "Okänd regionkod")
})

test_that("intern_varsel_tolka_manad och textfunktionerna", {
  manader <- seq(as.Date("2026-01-01"), by = "month", length.out = 3)
  expect_equal(rddiagramkatalog:::intern_varsel_tolka_manad("9999", manader), as.Date("2026-03-01"))
  expect_equal(rddiagramkatalog:::intern_varsel_tolka_manad("2026-02", manader), as.Date("2026-02-01"))
  expect_equal(rddiagramkatalog:::intern_varsel_manadtext(as.Date("2026-03-01")), "mars 2026")
  expect_equal(rddiagramkatalog:::intern_varsel_manadtext(as.Date("2026-03-01"), kort = TRUE), "mar 2026")
  expect_equal(rddiagramkatalog:::intern_varsel_intervalltext(manader), "jan 2026 till mar 2026")
  expect_equal(rddiagramkatalog:::intern_varsel_filnamnsdel("Västra Götaland"), "vastragotaland")
})

test_that("matt = 'antal' (standard) hämtar inga sysselsatta från SCB", {
  mocka_varsel()
  testthat::local_mocked_bindings(
    hamta_sysselsatta_lan_ar_scb = function(...) stop("ska inte anropas"),
    .package = "rdhamtadata"
  )
  expect_no_error(bygg(diagram = c("lan_manad", "tidsserie")))
})

test_that("per_1000: länsjämförelse delar med årets sysselsatta, med senaste publicerade år för 2026", {
  mocka_varsel(); mocka_sysselsatta()
  res <- bygg(diagram = "lan_manad", matt = "per_1000")
  expect_named(res, "varsel_lan_2026-05_per1000")
  d <- res[[1]]$data
  # maj 2026 finns inte i SCB:s serie: 2025 används. Dalarna 136 / 100 000, Stockholm 1 360 / 2 000 000
  expect_equal(d$total[d$lan == "Dalarna"], 136 / 100000 * 1000)
  expect_equal(d$total[d$lan == "Stockholm"], 1360 / 2000000 * 1000)
  expect_match(res[[1]]$labels$title, "per 1 000 sysselsatta och län i maj 2026")
  expect_match(res[[1]]$labels$caption, "dagbefolkning 2025")
})

test_that("per_1000 för tolv månader: summa av månaderna delat med årets (senaste) sysselsatta", {
  mocka_varsel(); mocka_sysselsatta()
  d <- bygg(diagram = "lan_12manader", matt = "per_1000")[[1]]$data
  antal_dalarna <- (sum(6:12) * 3 + sum(13:17) * 4) * 1 * 2
  expect_equal(d$total[d$lan == "Dalarna"], antal_dalarna / 100000 * 1000)
})

test_that("per_1000 i tidsserien: varje månad delas med sin egen års sysselsatta (2025 för 2026)", {
  mocka_varsel(); mocka_sysselsatta()
  res <- bygg(diagram = "tidsserie", matt = "per_1000")
  expect_named(res, "varsel_tidsserie_dalarna_per1000")
  d <- res[[1]]$data
  # 2025-06 = månad 6 (A+J = 3 * 6 * 2 = 36), 2026-03 = månad 15 (A+K = 4 * 15 * 2 = 120)
  expect_equal(d$total[d$manad_ar == "jun 2025"], 36 / 100000 * 1000)
  expect_equal(d$total[d$manad_ar == "mar 2026"], 120 / 100000 * 1000)
})

test_that("matt = c('antal', 'per_1000') ger båda, och näringsgrensdiagrammen bara som antal med ett meddelande", {
  mocka_varsel(); mocka_sysselsatta()
  expect_message(
    res <- bygg(diagram = c("lan_manad", "bransch_manad"), matt = c("antal", "per_1000")),
    "bara som antal"
  )
  expect_named(res, c("varsel_lan_2026-05", "varsel_lan_2026-05_per1000", "varsel_bransch_dalarna_2026-05"))
  expect_error(bygg(matt = "procent"))
})

test_that("Region Dalarnas branschindelning slår ihop SNI 2007 och SNI 2025 och använder alla tolv månader", {
  mocka_varsel()
  mocka_branschnyckel()
  d <- bygg(branschindelning = "rd", diagram = "bransch_12manader")[[1]]$data
  expect_setequal(as.character(d$bransch_etikett), c("Jord- och skogsbruk", "IT och kommunikation"))
  expect_equal(d$total[d$bransch_etikett == "Jord- och skogsbruk"], 2 * sum(6:17))
  # J (SNI 2007) t.o.m. mnr 12, K (SNI 2025) från mnr 13: båda blir "IT och kommunikation"
  expect_equal(d$total[d$bransch_etikett == "IT och kommunikation"], 4 * sum(6:12) + 6 * sum(13:17))
})

test_that("översättningen av SNI-avdelningar till Region Dalarnas branscher följer SNI-versionen", {
  mocka_branschnyckel()
  df <- tibble::tibble(sni_version = c("SNI 2007", "SNI 2025", "SNI 2025", "SNI 2007"),
                       sni_kod = c("K", "K", "Z", "X"), bransch = "x")
  res <- intern_varsel_bransch_rd(df)
  expect_equal(res$sni_kod, c("K", "J", "0", "0"))
  expect_equal(res$bransch, c("Okänt", "IT och kommunikation", "Okänt", "Okänt"))
})

test_that("visa_riket lägger till riket som egen svart stapel i länsjämförelsen", {
  mocka_varsel()
  d <- bygg(diagram = "lan_manad", visa_riket = TRUE)[[1]]
  expect_true("Riket" %in% as.character(d$data$lan))
  expect_true("#000000" %in% toupper(ggplot2::ggplot_build(d)$data[[1]]$fill) ||
                "#000000" %in% tolower(ggplot2::ggplot_build(d)$data[[1]]$fill))
  utan <- bygg(diagram = "lan_manad")[[1]]
  expect_false("Riket" %in% as.character(utan$data$lan))
})

test_that("farg_lan = 'gron' ger ljus- och mörkgrönt i länsjämförelsen", {
  mocka_varsel()
  fyllning <- function(gg) unique(ggplot2::ggplot_build(gg)$data[[1]]$fill)
  expect_setequal(fyllning(bygg(diagram = "lan_manad")[[1]]), rddiagram::diagramfarger("rus_tva_fokus"))
  expect_false(any(fyllning(bygg(diagram = "lan_manad", farg_lan = "gra_gron")[[1]]) %in%
                     rddiagram::diagramfarger("rus_tva_fokus")))
})

test_that("diagram utan varsel hoppas över men ritas om uteslut_tomma_diagram = FALSE", {
  testthat::local_mocked_bindings(
    hamta_varsel_lan_af = function(...) {
      df <- gor_varsel()
      df$antal[df$regionkod == "20"] <- 0L
      df
    },
    .package = "rdhamtadata"
  )
  expect_message(res <- bygg(diagram = c("tidsserie", "bransch_manad")), "Hoppar över")
  expect_length(res, 0)
  expect_named(bygg(diagram = "tidsserie", uteslut_tomma_diagram = FALSE), "varsel_tidsserie_dalarna")
})

test_that("näringsgrenar utan varsel tas bort om inte uteslut_branscher_utan_varsel = FALSE", {
  testthat::local_mocked_bindings(
    hamta_varsel_lan_af = function(...) {
      df <- gor_varsel()
      df$antal[df$sni_kod == "A"] <- 0L
      df
    },
    .package = "rdhamtadata"
  )
  d <- bygg(diagram = "bransch_manad")[[1]]$data
  expect_false("Jordbruk" %in% as.character(d$bransch_etikett))
  d2 <- bygg(diagram = "bransch_manad", uteslut_branscher_utan_varsel = FALSE)[[1]]$data
  expect_true("Jordbruk" %in% as.character(d2$bransch_etikett))
})
