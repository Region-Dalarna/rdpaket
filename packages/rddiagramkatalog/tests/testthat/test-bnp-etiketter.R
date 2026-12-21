test_that("intern_bnp_etikettplatser() väljer var n:te etikett och alltid den sista", {
  # 43 staplar, var 8:e: 1, 9, ..., 41. Sista (43) ligger närmare än 4 från 41 -> 41 tas bort
  expect_equal(intern_bnp_etikettplatser(43, 8), c(1, 9, 17, 25, 33, 43))
  expect_equal(intern_bnp_etikettplatser(43, 8, ta_bort_nast_sista = FALSE), c(1, 9, 17, 25, 33, 41, 43))
  # Sista ligger på ett ordinarie steg: inget att ta bort
  expect_equal(intern_bnp_etikettplatser(41, 8), c(1, 9, 17, 25, 33, 41))
  # Sista är långt från närmaste etikett: båda behålls
  expect_equal(intern_bnp_etikettplatser(37, 8), c(1, 9, 17, 25, 33, 37))
  expect_equal(intern_bnp_etikettplatser(0, 8), integer())
})
