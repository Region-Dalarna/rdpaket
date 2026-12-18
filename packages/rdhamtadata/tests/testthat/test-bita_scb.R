# hamta_bita_scb() mot påhittade svar från pxweb2r (inget nätverk).

mocka_bita <- function(env = parent.frame()) {
  anrop <- new.env()
  anrop$query <- list()
  testthat::local_mocked_bindings(
    pxweb2_get_metadata = function(id, ...) structure(list(id = id), class = "mockmeta"),
    pxweb2_get_values = function(table, ...) {
      list(
        Redovisningsgrupp = data.frame(code = c("a1", "a2", "a3"),
                                       label = c("16-24 år", "Samtliga personer", "Inkomstkvintil 1")),
        Kon = data.frame(code = c("1", "2"), label = c("män", "kvinnor")),
        Tid = data.frame(code = c("2024", "2025"), label = c("2024", "2025"))
      )
    },
    pxweb2_get_data = function(table, query, ...) {
      anrop$query[[table$id]] <- query
      grupper <- c("16-24 år", "Samtliga personer")[seq_along(query$Redovisningsgrupp)]
      d <- expand.grid(Kön = c("män", "kvinnor"), Redovisningsgrupp = grupper, AnvOmrade = c("Internetbank", "E-post"),
                       `Tabellinnehåll` = c("Antal", "Antal, felmarginal", "Andel", "Andel, felmarginal"),
                       `År` = c("2024", "2025"), stringsAsFactors = FALSE)
      d$value <- seq_len(nrow(d))
      d$AnvOmrade_kod <- "x"
      d
    },
    .package = "pxweb2r", .env = env
  )
  anrop
}

test_that("en tabell hämtas, kategorivariabeln döps om och måtten blir egna kolumner", {
  anrop <- mocka_bita()
  res <- hamta_bita_scb(tabeller = c(internetanvandning = "TAB4853"), tyst = TRUE)
  expect_named(res, c("tabell", "tabell_id", "kategori", "kon", "grupp", "grupptyp", "ar",
                      "antal", "antal_fm", "andel", "andel_fm"))
  expect_equal(unique(res$tabell), "internetanvandning")
  expect_equal(unique(res$tabell_id), "TAB4853")
  expect_setequal(res$kategori, c("Internetbank", "E-post"))
  expect_type(res$ar, "integer")
  expect_equal(nrow(res), 2 * 2 * 2 * 2)   # kön x grupp x kategori x år
  expect_setequal(res$grupptyp[res$grupp == "16-24 år"], "alder")
  expect_setequal(res$grupptyp[res$grupp == "Samtliga personer"], "ovrig")
})

test_that("grupp_monster väljer redovisningsgrupper och begränsar frågan till dem", {
  anrop <- mocka_bita()
  hamta_bita_scb(tabeller = c(a = "TAB1"), tyst = TRUE)
  expect_equal(anrop$query$TAB1$Redovisningsgrupp, c("a1", "a2"))   # åldersgrupp + samtliga, inte kvintil
  expect_equal(anrop$query$TAB1$Tid, "*")
  hamta_bita_scb(tabeller = c(a = "TAB2"), grupp_monster = "kvintil", tyst = TRUE)
  expect_equal(anrop$query$TAB2$Redovisningsgrupp, "a3")
  expect_error(hamta_bita_scb(tabeller = c(a = "TAB3"), grupp_monster = "finns inte", tyst = TRUE),
               "inga redovisningsgrupper matchar")
})

test_that("tabeller utan namn får tabell-id som namn och flera tabeller slås ihop", {
  mocka_bita()
  res <- hamta_bita_scb(tabeller = c("TAB1", x = "TAB2"), tyst = TRUE)
  expect_setequal(res$tabell, c("TAB1", "x"))
  expect_setequal(res$tabell_id, c("TAB1", "TAB2"))
})
