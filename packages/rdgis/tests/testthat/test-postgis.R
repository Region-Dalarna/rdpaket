test_that("postgis_tabell skapar en lättviktig referens och printar den", {
  x <- postgis_tabell(schema = "rutor", tabell = "rutlager")

  expect_identical(x$con, NA)
  expect_identical(x$schema, "rutor")
  expect_identical(x$tabell, "rutlager")
  expect_s3_class(x, "postgis_tabell")
  expect_output(print(x), "<postgis_tabell>rutor.rutlager")
})

test_that("PostGIS-skrivning återanvänder anslutningar som anroparen äger", {
  con <- structure(list(), class = "DBIConnection")

  resolved <- intern_postgis_con(con)

  expect_identical(resolved$con, con)
  expect_false(resolved$egen)
})

test_that("PostGIS-indexnamn inkluderar tabellen och ryms inom 63 tecken", {
  expect_identical(intern_postgis_indexnamn("vagar", "geom"), "vagar_geom_idx")
  expect_false(identical(
    intern_postgis_indexnamn("vagar", "geom"),
    intern_postgis_indexnamn("byggnader", "geom")
  ))
  long_table <- paste(rep("x", 80), collapse = "")
  expect_equal(nchar(intern_postgis_indexnamn(long_table, "geom")), 63)
})

test_that("saknat CRS varnar om SRID 0 och hur CRS kan anges", {
  skip_if_not_installed("sf")

  inlas_sf <- sf::st_sf(geometry = sf::st_sfc(sf::st_point(c(1, 2))))

  expect_warning(
    intern_postgis_varna_om_saknat_crs(inlas_sf),
    regexp = "SRID 0.*sf::st_set_crs.*sf::st_transform"
  )
})
