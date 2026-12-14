test_that("intern_periodfonster_aktiv: fönster inom samma år", {
  # 1 mars - 30 april
  expect_false(intern_periodfonster_aktiv(3, 1, 4, 30, as.Date("2026-02-28")))
  expect_true(intern_periodfonster_aktiv(3, 1, 4, 30, as.Date("2026-03-01")))
  expect_true(intern_periodfonster_aktiv(3, 1, 4, 30, as.Date("2026-04-15")))
  expect_true(intern_periodfonster_aktiv(3, 1, 4, 30, as.Date("2026-04-30")))
  expect_false(intern_periodfonster_aktiv(3, 1, 4, 30, as.Date("2026-05-01")))
})

test_that("intern_periodfonster_aktiv: fönster över årsskiftet (som jul: 1 dec - 6 jan)", {
  expect_false(intern_periodfonster_aktiv(12, 1, 1, 6, as.Date("2026-11-30")))
  expect_true(intern_periodfonster_aktiv(12, 1, 1, 6, as.Date("2026-12-01")))
  expect_true(intern_periodfonster_aktiv(12, 1, 1, 6, as.Date("2026-12-24")))
  expect_true(intern_periodfonster_aktiv(12, 1, 1, 6, as.Date("2026-12-31")))
  expect_true(intern_periodfonster_aktiv(12, 1, 1, 6, as.Date("2027-01-01")))
  expect_true(intern_periodfonster_aktiv(12, 1, 1, 6, as.Date("2027-01-06")))
  expect_false(intern_periodfonster_aktiv(12, 1, 1, 6, as.Date("2027-01-07")))
})

test_that("intern_periodfonster_aktiv: enstaka dag (start = slut)", {
  expect_true(intern_periodfonster_aktiv(6, 6, 6, 6, as.Date("2026-06-06")))
  expect_false(intern_periodfonster_aktiv(6, 6, 6, 6, as.Date("2026-06-07")))
  expect_false(intern_periodfonster_aktiv(6, 6, 6, 6, as.Date("2026-06-05")))
})

test_that("sasongspynt_aktiv: FALSE om perioden inte går att hämta (ingen DB i test)", {
  expect_false(sasongspynt_aktiv("jul"))
})

test_that("intern_sasong_prioritetsordning: säsongen först i kodordningen vinner", {
  kodordning <- c("jul", "pask", "sommar")
  expect_equal(intern_sasong_prioritetsordning(c("sommar", "jul"), kodordning), c("jul", "sommar"))
  expect_equal(intern_sasong_prioritetsordning(c("pask", "sommar"), kodordning), c("pask", "sommar"))
  expect_equal(intern_sasong_prioritetsordning("jul", kodordning), "jul")
})

test_that("intern_valj_aktiv_sasong: ingen rad -> NULL", {
  installningar <- data.frame(sasong = character(0), figur = character(0),
                              ljusslinga_tema = character(0), standard_pa = logical(0),
                              stringsAsFactors = FALSE)
  expect_null(intern_valj_aktiv_sasong(installningar, "testapp"))
})

test_that("intern_valj_aktiv_sasong: väljer den enda aktiva säsongen", {
  installningar <- data.frame(sasong = c("jul", "pask"), figur = c("cykel", "bil"),
                              ljusslinga_tema = NA_character_, standard_pa = FALSE,
                              stringsAsFactors = FALSE)
  testthat::local_mocked_bindings(
    sasongspynt_aktiv = function(sasong, ...) identical(sasong, "jul")
  )
  resultat <- intern_valj_aktiv_sasong(installningar, "testapp")
  expect_equal(resultat$sasong, "jul")
  expect_equal(resultat$figur, "cykel")
})

test_that("intern_valj_aktiv_sasong: skyddsnät - kodordningen vinner vid (ej avsedd) överlappning", {
  installningar <- data.frame(sasong = c("pask", "jul"), figur = c("bil", "cykel"),
                              ljusslinga_tema = NA_character_, standard_pa = FALSE,
                              stringsAsFactors = FALSE)
  testthat::local_mocked_bindings(
    sasongspynt_aktiv = function(sasong, ...) TRUE,   # båda "aktiva" samtidigt - ska inte kunna hända
    sasongspynt_giltiga_sasonger = function() {
      data.frame(sasong = c("jul", "pask"), namn = c("Jul", "Påsk"), stringsAsFactors = FALSE)
    }
  )
  expect_warning(
    resultat <- intern_valj_aktiv_sasong(installningar, "testapp"),
    "flera säsonger aktiva samtidigt"
  )
  # "jul" står först i den (mockade) kodordningen och ska vinna, trots att "pask" kom
  # först i installningar-data.framen.
  expect_equal(resultat$sasong, "jul")
})
