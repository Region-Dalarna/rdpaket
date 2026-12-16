# diag_inflyttare_kvarboende_5_ar_kommun_mikrodata_scb() mot påhittad data (ingen G:-fil behövs).
mocka_kvarboende <- function(env = parent.frame(), ar_som_text = FALSE) {
  testthat::local_mocked_bindings(
    sakerstall_indatafil = function(...) invisible(TRUE), .package = "rdverktyg", .env = env
  )
  testthat::local_mocked_bindings(
    read_xlsx = function(...) {
      tibble::tibble(
        Ar = if (ar_som_text) as.character(rep(2000:2009, 2)) else rep(2000:2009, 2),
        andel = c(40 + 1:10, 60 - 2 * (1:10)),
        Kommun_namn = rep(c("Falun", "Mora"), each = 10)
      )
    },
    .package = "readxl", .env = env
  )
}

kor <- function(...) diag_inflyttare_kvarboende_5_ar_kommun_mikrodata_scb(skriv_diagramfil = FALSE, ...)

test_that("utan trendlinje är diagrammet oförändrat", {
  mocka_kvarboende()
  res <- kor()
  expect_named(res, "andel_kvarboende_inflytt_2000-2009")
  expect_false(any(vapply(res[[1]]$layers, function(l) inherits(l$geom, "GeomSmooth"), logical(1))))
})

test_that("visa_trendlinje lägger till en trendlinje per kommun och märker filnamnet", {
  mocka_kvarboende()
  for (metod in c("lm", "loess")) {
    res <- kor(visa_trendlinje = TRUE, trendlinje_metod = metod)
    expect_named(res, "andel_kvarboende_inflytt_2000-2009_trend")
    b <- ggplot2::ggplot_build(res[[1]])
    lager <- which(vapply(res[[1]]$layers, function(l) inherits(l$geom, "GeomSmooth"), logical(1)))
    expect_length(lager, 1)
    expect_setequal(unique(b$data[[lager]]$PANEL), factor(1:2))
  }
  expect_error(kor(visa_trendlinje = TRUE, trendlinje_metod = "x"))
})

test_that("trendlinjen hamnar på stapelns läge också när inflyttningsåret är text (diskret x-axel)", {
  mocka_kvarboende(ar_som_text = TRUE)
  res <- kor(visa_trendlinje = TRUE)
  b <- ggplot2::ggplot_build(res[[1]])
  lager <- which(vapply(res[[1]]$layers, function(l) inherits(l$geom, "GeomSmooth"), logical(1)))
  stapel <- b$data[[1]]
  # linjen ska ligga inom staplarnas x-intervall (1..10), inte på årtalen
  expect_lte(max(b$data[[lager]]$x), max(stapel$xmax))
  expect_gte(min(b$data[[lager]]$x), min(stapel$xmin))
})
