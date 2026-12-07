# Hjälpfunktioner: ett litet sf-lager med/utan CRS och ett tomt lager
lager_med_rader <- function(crs = sf::NA_crs_) {
  sf::st_sf(id = 1:2, geometry = sf::st_sfc(sf::st_point(c(0, 0)), sf::st_point(c(1, 1)), crs = crs))
}
tomt_lager <- function() lager_med_rader()[0, ]

test_that("tomt lager utan filter ger fel", {
  testthat::local_mocked_bindings(postgis_postgistabell_till_sf = function(...) tomt_lager())
  expect_error(hamta_karta("kommun"), "är tomt")
})

test_that("tomt lager med regionkoder ger varning och får EPSG:3006", {
  testthat::local_mocked_bindings(postgis_postgistabell_till_sf = function(...) tomt_lager())
  expect_warning(x <- hamta_karta("kommun", regionkoder = "20"), "Inga rader")
  expect_equal(sf::st_crs(x)$epsg, 3006L)
})

test_that("lager med rader utan CRS ger varning och CRS förblir NA", {
  testthat::local_mocked_bindings(postgis_postgistabell_till_sf = function(...) lager_med_rader())
  expect_warning(x <- hamta_karta("kommun"), "saknar koordinatreferens")
  expect_true(is.na(sf::st_crs(x)))
})

test_that("lager med rader och CRS 3006 ger varken fel eller varning", {
  testthat::local_mocked_bindings(postgis_postgistabell_till_sf = function(...) lager_med_rader(3006))
  expect_no_error(expect_no_warning(x <- hamta_karta("kommun")))
  expect_equal(sf::st_crs(x)$epsg, 3006L)
})

test_that("kontrollera = FALSE returnerar objektet oförändrat", {
  testthat::local_mocked_bindings(postgis_postgistabell_till_sf = function(...) tomt_lager())
  x <- hamta_karta("kommun", kontrollera = FALSE)
  expect_equal(nrow(x), 0L)
  expect_true(is.na(sf::st_crs(x)))
})

test_that("deso har desokod som id-kolumn", {
  tab <- hamta_karttabell()
  expect_equal(tab$id_kol[tab$namn == "deso"], "desokod")
})
