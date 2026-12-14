test_that("jul_period: 1 december - 6 januari", {
  expect_false(jul_period(as.Date("2026-11-30")))
  expect_true(jul_period(as.Date("2026-12-01")))
  expect_true(jul_period(as.Date("2026-12-24")))
  expect_true(jul_period(as.Date("2027-01-06")))
  expect_false(jul_period(as.Date("2027-01-07")))
})

test_that("julspecial: genererar giltiga UI-taggar för alla figurer utan att kasta fel", {
  alla <- c("cykel", "buss", "lastbil", "bil", "raket",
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
