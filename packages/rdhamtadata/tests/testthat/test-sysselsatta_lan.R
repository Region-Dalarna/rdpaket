# hamta_sysselsatta_lan_ar_scb() med påhittade SCB-svar (pxweb2r mockas, inget nätverk).
# RAMS (TAB900 2008-2018, TAB5837 2019-2021) summeras över kön och näringsgren; BAS (TAB3785, 2020-) har
# totalrader. Åren 2020-2021 ska komma från BAS, inte från RAMS-tabellen TAB5837.
mocka_scb_sysselsatta <- function(env = parent.frame()) {
  tider <- list(TAB900 = as.character(2008:2018), TAB5837 = as.character(2019:2021), TAB3785 = as.character(2020:2022))
  anrop <- new.env()
  anrop$tab <- character(0)
  rams <- function(tabell, ar) {
    # två näringsgrenar x två kön, 10 per cell -> 40 per län/år (och 400 för riket)
    rader <- expand.grid(region_kod = c("00", "20"), sni = c("A", "00"), kon = c("män", "kvinnor"), ar = ar,
                         stringsAsFactors = FALSE)
    data.frame(
      region_kod = rader$region_kod,
      region = ifelse(rader$region_kod == "00", "Riket", "20 Dalarnas län"),
      `näringsgren sni 2007_kod` = rader$sni, `näringsgren SNI 2007` = "x", kön = rader$kon,
      tabellinnehåll = "Antal", år = rader$ar,
      value = ifelse(rader$region_kod == "00", 100, 10),
      check.names = FALSE, stringsAsFactors = FALSE
    )
  }
  bas <- function(ar) {
    rader <- expand.grid(region_kod = c("00", "20"), ar = ar, stringsAsFactors = FALSE)
    data.frame(
      region_kod = rader$region_kod,
      region = ifelse(rader$region_kod == "00", "Riket", "Dalarnas län"),
      `näringsgren sni 2007_kod` = "A-U+US", `näringsgren SNI 2007` = "Total", kön = "totalt",
      födelseregion = "totalt", tabellinnehåll = "sysselsatta efter arbetsställets belägenhet", år = rader$ar,
      value = ifelse(rader$region_kod == "00", 1000, 100) + as.integer(rader$ar) - 2000,
      check.names = FALSE, stringsAsFactors = FALSE
    )
  }
  testthat::local_mocked_bindings(
    pxweb2_get_values = function(table, variable, ...) {
      if (variable == "Tid") return(data.frame(code = tider[[table]]))
      data.frame(code = c("000005FG", "000005FH"),
                 label = c("sysselsatta efter arbetsställets belägenhet", "sysselsatta efter bostadens belägenhet"))
    },
    pxweb2_get_data = function(table, query, ...) {
      anrop$tab <- c(anrop$tab, table)
      if (table == "TAB3785") {
        expect_equal(query$ContentsCode, "000005FG")   # bara dagbefolkning
        return(bas(if (identical(query$Tid, "*")) tider$TAB3785 else query$Tid))
      }
      rams(table, query$Tid)
    },
    .package = "pxweb2r", .env = env
  )
  anrop
}

test_that("RAMS summeras över kön och näringsgren, BAS tas från 2020 och Riket ingår", {
  rm(list = ls(rdhamtadata:::sysselsatta_lan_cache), envir = rdhamtadata:::sysselsatta_lan_cache)
  mocka_scb_sysselsatta()
  df <- rdhamtadata::hamta_sysselsatta_lan_ar_scb()
  expect_named(df, c("regionkod", "region", "ar", "sysselsatta", "kalla"))
  expect_equal(sort(unique(df$regionkod)), c("00", "20"))
  expect_equal(unique(df$region[df$regionkod == "20"]), "Dalarnas län")
  # år 2008-2019 från RAMS: 2 näringsgrenar x 2 kön x 10 = 40 (riket 400)
  rams_ar <- df[df$kalla == "RAMS" & df$regionkod == "20", ]
  expect_equal(sort(rams_ar$ar), 2008:2019)
  expect_true(all(rams_ar$sysselsatta == 40))
  expect_true(all(df$sysselsatta[df$kalla == "RAMS" & df$regionkod == "00"] == 400))
  # 2020 och framåt från BAS (inte från TAB5837 som också har 2020-2021)
  bas <- df[df$kalla == "BAS" & df$regionkod == "20", ]
  expect_equal(sort(bas$ar), 2020:2022)
  expect_equal(bas$sysselsatta[bas$ar == 2021], 100 + 21)
  # inga dubbletter
  expect_equal(nrow(df), nrow(dplyr::distinct(df, regionkod, ar)))
})

test_that("resultatet cachas under sessionen och hamta_ny hämtar om", {
  rm(list = ls(rdhamtadata:::sysselsatta_lan_cache), envir = rdhamtadata:::sysselsatta_lan_cache)
  withr::defer(rm(list = ls(rdhamtadata:::sysselsatta_lan_cache), envir = rdhamtadata:::sysselsatta_lan_cache))
  anrop <- mocka_scb_sysselsatta()
  rdhamtadata::hamta_sysselsatta_lan_ar_scb()
  antal_forsta <- length(anrop$tab)
  rdhamtadata::hamta_sysselsatta_lan_ar_scb()
  expect_equal(length(anrop$tab), antal_forsta)          # andra anropet kom ur cachen
  rdhamtadata::hamta_sysselsatta_lan_ar_scb(hamta_ny = TRUE)
  expect_gt(length(anrop$tab), antal_forsta)
})
