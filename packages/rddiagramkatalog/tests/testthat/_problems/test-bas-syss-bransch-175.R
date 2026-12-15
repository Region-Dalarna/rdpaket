# Extracted from test-bas-syss-bransch.R:175

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "rddiagramkatalog", path = "..")
attach(test_env, warn.conflicts = FALSE)

# prequel ----------------------------------------------------------------------
bransch_def <- data.frame(
  kod = c("Total", "A", "B+C", "F"),
  namn = c("Total", "jordbruk", "industri", "bygg"),
  bas = c(0, 100, 200, 0),     # bygg: 0 i första perioden -> procent saknas
  steg = c(0, 10, -20, 5),
  stringsAsFactors = FALSE
)
gor_tabell <- function(perioder, tidnamn) {
  rader <- expand.grid(
    kon = c("män", "kvinnor", "totalt"),
    fod = c("totalt", "inrikes född", "utrikes född"),
    bransch = seq_len(nrow(bransch_def)),
    tid = perioder,
    stringsAsFactors = FALSE
  )
  per_nr <- match(rader$tid, sort(unique(perioder)))
  verkligt_nr <- match(rader$tid, perioder)
  faktor <- ifelse(rader$kon == "totalt", 2, 1)
  df <- data.frame(
    region_kod = "20", region = "Dalarnas län", kön = rader$kon,
    `näringsgren sni 2007_kod` = bransch_def$kod[rader$bransch],
    `näringsgren SNI 2007` = bransch_def$namn[rader$bransch],
    födelseregion = rader$fod,
    tabellinnehåll = "sysselsatta efter arbetsställets belägenhet",
    tid = rader$tid,
    value = (bransch_def$bas[rader$bransch] + bransch_def$steg[rader$bransch] * verkligt_nr) * faktor,
    check.names = FALSE, stringsAsFactors = FALSE
  )
  names(df)[names(df) == "tid"] <- tidnamn
  df
}
mocka_scb <- function(tabell, perioder, tidnamn, env = parent.frame()) {
  testthat::local_mocked_bindings(
    pxweb2_get_values = function(table, variable, ...) data.frame(code = perioder),
    pxweb2_get_data = function(table, query, ...) {
      expect_equal(table, tabell)
      df <- gor_tabell(perioder, tidnamn)
      df[df[[tidnamn]] %in% query$Tid, ]
    },
    .package = "pxweb2r", .env = env
  )
  testthat::local_mocked_bindings(
    intern_hamta_branschnyckel = function() {
      data.frame(Br15kod = c("A", "B+C", "F"), Bransch = c("Jord- och skogsbruk", "Tillverkning", "Bygg"))
    },
    .env = env
  )
}
kvartal <- c("2025K3", "2025K4", "2026K1", "2026K2", "2026K3")
manader <- c("2025M09", "2025M10", "2026M08", "2026M09")

# test -------------------------------------------------------------------------
mocka_scb("TAB3784", manader, "månad")
res <- diag_bas_syss_per_bransch_manad_jmfr_1ar_tillbaka_scb(
    skriv_diagramfil = FALSE, returnera_data = TRUE, dela_upp_pa = "ingen", jamfor_antal_manader_bakat = 3
  )
chart_df <- get("chart_df", envir = .GlobalEnv)
withr::defer(rm("chart_df", envir = .GlobalEnv))
expect_match(names(res), "^bas_syss_Dalarnas_län_sep_ar2026_jmfrt_med_sep_ar2025_dagbef_totalt$")
