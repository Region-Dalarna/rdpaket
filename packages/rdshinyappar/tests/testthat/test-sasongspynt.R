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
