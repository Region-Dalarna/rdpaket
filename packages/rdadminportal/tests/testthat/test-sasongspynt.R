test_that("intern_validera_sasongspynt_period kräver en giltig säsong", {
  expect_error(intern_validera_sasongspynt_period("midsommar", 6, 20, 6, 24), "Ogiltig sasong")
})

test_that("intern_validera_sasongspynt_period kräver giltiga månader/dagar", {
  expect_error(intern_validera_sasongspynt_period("jul", 13, 1, 1, 6), "manad")
  expect_error(intern_validera_sasongspynt_period("jul", 12, 32, 1, 6), "dag")
  expect_true(intern_validera_sasongspynt_period("jul", 12, 1, 1, 6))
})

fonster <- function(start_manad, start_dag, slut_manad, slut_dag) {
  list(start_manad = start_manad, start_dag = start_dag, slut_manad = slut_manad, slut_dag = slut_dag)
}

test_that("intern_periodfonster_dagar: enkelt fönster inom samma år", {
  dagar <- intern_periodfonster_dagar(3, 1, 3, 3)
  expect_length(dagar, 3)
  expect_equal(format(dagar, "%m-%d"), c("03-01", "03-02", "03-03"))
})

test_that("intern_periodfonster_dagar: fönster över årsskiftet", {
  dagar <- intern_periodfonster_dagar(12, 30, 1, 2)
  expect_equal(format(dagar, "%m-%d"), c("12-30", "12-31", "01-01", "01-02"))
})

test_that("intern_perioder_overlapp: inget overlapp mellan åtskilda fönster", {
  a <- fonster(3, 1, 3, 10)
  b <- fonster(4, 1, 4, 10)
  expect_null(intern_perioder_overlapp(a, b))
})

test_that("intern_perioder_overlapp: upptäcker overlapp, även över årsskiftet", {
  jul <- fonster(12, 1, 1, 6)
  vinter <- fonster(12, 20, 3, 1)
  overlapp <- intern_perioder_overlapp(jul, vinter)
  expect_false(is.null(overlapp))
  # Kronologiskt först/sist (INTE numeriskt min()/max(), som skulle ge fel svar över ett årsskifte).
  expect_equal(format(overlapp[1], "%m-%d"), "12-20")
  expect_equal(format(overlapp[length(overlapp)], "%m-%d"), "01-06")
})

test_that("intern_perioder_overlapp_kant: overlapp i slutet av ramen", {
  jul <- fonster(12, 1, 1, 6)
  vinter <- fonster(12, 20, 3, 1)
  overlapp <- intern_perioder_overlapp(jul, vinter)
  expect_equal(intern_perioder_overlapp_kant(jul, overlapp), "slut")
  expect_equal(intern_perioder_overlapp_kant(vinter, overlapp), "start")
})

test_that("intern_perioder_overlapp_kant: NA när ramen är helt innesluten i overlappet", {
  liten <- fonster(6, 10, 6, 15)
  stor  <- fonster(6, 1, 6, 30)
  overlapp <- intern_perioder_overlapp(liten, stor)
  expect_true(is.na(intern_perioder_overlapp_kant(liten, overlapp)))
  expect_true(is.na(intern_perioder_overlapp_kant(stor, overlapp)))
})

test_that("intern_perioder_overlapp_kant: NA när overlappet sitter mitt inne (ingen kant berörd)", {
  # 'stor' sträcker sig 1-30 juni, overlappet (10-15 juni) rör varken dess start eller slut.
  stor <- fonster(6, 1, 6, 30)
  overlapp <- as.Date(c("2024-06-10", "2024-06-11", "2024-06-12", "2024-06-13", "2024-06-14", "2024-06-15"))
  expect_true(is.na(intern_perioder_overlapp_kant(stor, overlapp)))
})

test_that("sasongspynt_period_krymp: klipper rätt kant", {
  overlapp <- as.Date(c("2024-12-20", "2024-12-21", "2024-12-22", "2024-12-23", "2024-12-24",
                       "2024-12-25", "2024-12-26", "2024-12-27", "2024-12-28", "2024-12-29",
                       "2024-12-30", "2024-12-31", "2024-01-01", "2024-01-02", "2024-01-03",
                       "2024-01-04", "2024-01-05", "2024-01-06"))
  # jul (1 dec - 6 jan) krymps i sin SLUT-kant -> ska sluta 19 dec istället.
  krympt_jul <- sasongspynt_period_krymp(12, 1, 1, 6, overlapp, kant = "slut")
  expect_equal(krympt_jul$slut_manad, 12)
  expect_equal(krympt_jul$slut_dag, 19)
  expect_equal(krympt_jul$start_manad, 12)
  expect_equal(krympt_jul$start_dag, 1)

  # vinter (20 dec - 1 mars) krymps i sin START-kant -> ska börja 7 jan istället.
  krympt_vinter <- sasongspynt_period_krymp(12, 20, 3, 1, overlapp, kant = "start")
  expect_equal(krympt_vinter$start_manad, 1)
  expect_equal(krympt_vinter$start_dag, 7)
  expect_equal(krympt_vinter$slut_manad, 3)
  expect_equal(krympt_vinter$slut_dag, 1)
})

test_that("sasongspynt_period_overlapp: NULL om inget annat fönster finns", {
  testthat::local_mocked_bindings(
    sasongspynt_period_lista = function() {
      data.frame(sasong = character(0), start_manad = integer(0), start_dag = integer(0),
                slut_manad = integer(0), slut_dag = integer(0), stringsAsFactors = FALSE)
    }
  )
  expect_null(sasongspynt_period_overlapp("jul", 12, 1, 1, 6))
})

test_that("sasongspynt_period_overlapp: hittar overlapp mot en annan sparad säsong", {
  testthat::local_mocked_bindings(
    sasongspynt_period_lista = function() {
      data.frame(sasong = "jul", start_manad = 12, start_dag = 1, slut_manad = 1, slut_dag = 6,
                stringsAsFactors = FALSE)
    }
  )
  resultat <- sasongspynt_period_overlapp("vinter", 12, 20, 3, 1)
  expect_equal(resultat$mot_sasong, "jul")
  expect_equal(resultat$kant_befintlig, "slut")
  expect_equal(resultat$kant_ny, "start")
})
