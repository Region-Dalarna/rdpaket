test_that("jul_period: 1 december - 6 januari", {
  expect_false(jul_period(as.Date("2026-11-30")))
  expect_true(jul_period(as.Date("2026-12-01")))
  expect_true(jul_period(as.Date("2026-12-24")))
  expect_true(jul_period(as.Date("2027-01-06")))
  expect_false(jul_period(as.Date("2027-01-07")))
})

test_that("julspecial: genererar giltiga UI-taggar för alla figurer utan att kasta fel", {
  alla <- c("cykel", "buss", "lastbil", "bil", "raket", "foretag",
           "gang_knyte", "gang_sack", "gang_lykta", "gang_portfolj",
           "gang_bok", "gang_platta", "gang_pepparkakshus", "gang_ingen")
  for (f in alla) {
    resultat <- julspecial(figur = f, aktiv = TRUE)
    expect_s3_class(resultat, "shiny.tag.list")
    html <- as.character(resultat)
    expect_match(html, "<script>", fixed = TRUE)
    # Varje figur-funktion ska faktiskt kallas (byggFigur/byggScenX) - en platt tom sträng
    # eller ett JS-fel skulle ändå producera giltig HTML, så detta fångar inte allt, men
    # säkerställer åtminstone att inget R-fel uppstår för någon av figurerna.
  }
})

test_that("julspecial: ogiltig figur ger ett tydligt fel", {
  expect_error(julspecial(figur = "finns_inte"), "should be one of")
})

test_that("julspecial: aktiv = FALSE ger NULL (inget pynt)", {
  expect_null(julspecial(figur = "cykel", aktiv = FALSE))
})

test_that("katalogen i sasongspynt_figurer() och julspecial()s giltiga figurer stämmer överens", {
  katalog <- sasongspynt_figurer("jul")$figur
  # julspecial() avslöjar inte sin giltiga-figurer-lista direkt, men ett fel på en ogiltig
  # figur nämner dem alla - testar istället att katalogens figurer funkar OCH att det inte
  # finns fler figurer i julspecial() som saknas i katalogen (annars syns de aldrig i
  # Adminportalens figurväljare).
  fel <- tryCatch(julspecial(figur = "definitivt_ingen_giltig_figur"), error = function(e) e)
  giltiga_i_julspecial <- trimws(strsplit(sub(".*should be one of ", "", conditionMessage(fel)), ",")[[1]])
  giltiga_i_julspecial <- gsub('["“”]', "", giltiga_i_julspecial)

  expect_setequal(katalog, giltiga_i_julspecial)
  for (f in katalog) {
    expect_no_error(julspecial(figur = f, aktiv = TRUE))
  }
})
