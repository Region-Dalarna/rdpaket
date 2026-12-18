# Manifestet och ar/rapport-tolkningen testas för sig (utan nätverk). Själva inläsningen av olika
# uppställningar verifieras i stället mot en facit-fil i rProjekt/internetstiftelsen (se
# test/regressionstest_2026.R där), eftersom den kräver riktiga tabellbilagor.

test_that("manifestet är internt konsekvent", {
  m <- intern_soi_manifest()
  expect_true(all(c("ar", "karna", "rapport", "filnamn", "url", "uppstallning") %in% names(m)))
  expect_false(anyNA(m$ar))
  expect_false(anyNA(m$karna))
  expect_false(anyNA(m$filnamn))
  expect_false(anyNA(m$url))
  expect_true(all(startsWith(m$url, "https://")))
  expect_false(any(duplicated(m$filnamn)))
  # 2014 finns bara som sidostudier (Pensionärerna, Eleverna), ingen kärndata
  expect_false(2014L %in% m$ar[m$karna])
})

test_that("intern_soi_tolka_ar() tolkar NULL, år och 'alla' korrekt", {
  expect_null(intern_soi_tolka_ar(NULL, "karna"))
  expect_equal(intern_soi_tolka_ar(c(2020, 2021), "karna"), c(2020L, 2021L))
  expect_equal(intern_soi_tolka_ar(2019L, "karna"), 2019L)

  karna_ar <- intern_soi_tolka_ar("alla", "karna")
  expect_false(2014L %in% karna_ar)
  expect_true(2026L %in% karna_ar)
  expect_true(is.integer(karna_ar))

  alla_ar <- intern_soi_tolka_ar("alla", "alla")
  expect_true(2014L %in% alla_ar)
  expect_true(length(alla_ar) >= length(karna_ar))
})

test_that("ett år utan tabellbilagor i manifestet ger ett tydligt fel", {
  expect_error(
    hamta_svenskarna_och_internet_internetstiftelsen(ar = 1999, mapp = tempdir()),
    "Hittar ingen tabellbilaga"
  )
})
