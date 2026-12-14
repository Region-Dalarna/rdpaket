test_that("intern_validera_sasongspynt_period kräver en giltig säsong", {
  expect_error(intern_validera_sasongspynt_period("midsommar", 6, 20, 6, 24), "Ogiltig sasong")
})

test_that("intern_validera_sasongspynt_period kräver giltiga månader/dagar", {
  expect_error(intern_validera_sasongspynt_period("jul", 13, 1, 1, 6), "manad")
  expect_error(intern_validera_sasongspynt_period("jul", 12, 32, 1, 6), "dag")
  expect_true(intern_validera_sasongspynt_period("jul", 12, 1, 1, 6))
})
