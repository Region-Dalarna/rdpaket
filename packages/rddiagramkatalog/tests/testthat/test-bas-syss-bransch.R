# diag_bas_syss_per_bransch_manad/kvartal_jmfr_1ar_tillbaka_scb och deras gemensamma logik, mot
# påhittad data (ingen SCB-uppkoppling behövs).

# Påhittad SCB-tabell: tre branscher, fyra perioder, kön (män/kvinnor/totalt) och födelseregion
# (totalt/inrikes/utrikes). Värdena är konstruerade så att förändringen går att räkna ut för hand:
# värdet för en period = bas + steg * periodnummer, där bas och steg är satta per bransch.
bransch_def <- data.frame(
  kod = c("Total", "A", "B+C", "F"),
  namn = c("Total", "jordbruk", "industri", "bygg"),
  bas = c(0, 100, 200, 0),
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

test_that("kvartalsfunktionen jämför mot samma kvartal ett år tillbaka och räknar rätt", {
  mocka_scb("TAB3786", kvartal, "kvartal")
  res <- diag_bas_syss_per_bransch_kvartal_jmfr_1ar_tillbaka_scb(
    skriv_diagramfil = FALSE, returnera_data = TRUE, dela_upp_pa = "ingen", jamfor_antal_kvartal_bakat = 4
  )
  chart_df <- get("chart_df", envir = .GlobalEnv)
  withr::defer(rm("chart_df", envir = .GlobalEnv))

  expect_named(res, "bas_syss_Dalarna_kvartal3_ar2026_jmfrt_med_kvartal3_ar2025_dagbef_totalt",
               ignore.order = FALSE)
  expect_true(all(c("2026K3", "2025K3") %in% names(chart_df)))
  # steg * 4 kvartal, x2 för "totalt"
  jordbruk <- chart_df[chart_df$Bransch == "Jord- och skogsbruk", ]
  expect_equal(jordbruk$diff, 10 * 4 * 2 * 1)
  industri <- chart_df[chart_df$Bransch == "Tillverkning", ]
  expect_equal(industri$diff, -20 * 4 * 2)
  expect_s3_class(res[[1]], "ggplot")
})

test_that("kvartalsfunktionen: titel och tid_koder för ett valt kvartal", {
  mocka_scb("TAB3786", kvartal, "kvartal")
  res <- diag_bas_syss_per_bransch_kvartal_jmfr_1ar_tillbaka_scb(
    skriv_diagramfil = FALSE, tid_koder = "2026K1", jamfor_antal_kvartal_bakat = 1, dela_upp_pa = "ingen"
  )
  expect_match(res[[1]]$labels$title, "kvartal 1 år 2026 jämfört med kvartal 4 år 2025")
  expect_match(names(res), "kvartal1_ar2026_jmfrt_med_kvartal4_ar2025")
})

test_that("kvartalsfunktionen ger tydliga fel för kvartal som inte finns", {
  mocka_scb("TAB3786", kvartal, "kvartal")
  expect_error(
    diag_bas_syss_per_bransch_kvartal_jmfr_1ar_tillbaka_scb(skriv_diagramfil = FALSE, tid_koder = "2099K1"),
    "finns inte i tabellen"
  )
  expect_error(
    diag_bas_syss_per_bransch_kvartal_jmfr_1ar_tillbaka_scb(skriv_diagramfil = FALSE, tid_koder = "2025K4"),
    "Det finns inget kvartal"
  )
})

test_that("forandring = 'procent': procent mot jämförelseperioden", {
  mocka_scb("TAB3786", kvartal, "kvartal")
  res <- diag_bas_syss_per_bransch_kvartal_jmfr_1ar_tillbaka_scb(
    skriv_diagramfil = FALSE, returnera_data = TRUE, dela_upp_pa = "ingen", forandring = "procent"
  )
  chart_df <- get("chart_df", envir = .GlobalEnv)
  withr::defer(rm("chart_df", envir = .GlobalEnv))

  # jordbruk: (100+10*5)*2 = 300 nu, (100+10*1)*2 = 220 då
  jordbruk <- chart_df[chart_df$Bransch == "Jord- och skogsbruk", ]
  expect_equal(jordbruk$diff_procent, (300 - 220) / 220 * 100)
  # inga oändliga värden (division med 0 ger NA, inte Inf)
  expect_false(any(is.infinite(chart_df$diff_procent)))
  expect_match(res[[1]]$labels$title, "^Procentuell förändring")
  expect_match(names(res), "_procent$")
})

test_that("procent blir NA när jämförelseperiodens värde är 0", {
  df <- data.frame(Bransch = c("a", "b"), `2026K3` = c(5, 5), `2025K3` = c(0, 4), check.names = FALSE)
  nivaer <- intern_bas_syss_bransch_nivaer(df, "2026K3", "2025K3", "procent", "fallande")
  # a saknar procenttal och hamnar längst ned (först i nivåerna); b har +25 %
  expect_equal(nivaer, c("a", "b"))
})

test_that("sortering: fallande ger största förändringen överst, stigande minsta överst", {
  df <- data.frame(Bransch = c("a", "b", "c"), `2026K3` = c(10, 30, 20), `2025K3` = c(10, 10, 10), check.names = FALSE)
  # nivåerna räknas nedifrån och upp i ett liggande diagram
  expect_equal(intern_bas_syss_bransch_nivaer(df, "2026K3", "2025K3", "antal", "fallande"), c("a", "c", "b"))
  expect_equal(intern_bas_syss_bransch_nivaer(df, "2026K3", "2025K3", "antal", "stigande"), c("b", "c", "a"))
})

test_that("sortering på summerade värden över grupperna, procent på de summerade värdena", {
  df <- data.frame(
    Bransch = c("a", "a", "b", "b"),
    `2026K3` = c(10, 10, 100, 100), `2025K3` = c(5, 5, 100, 100),
    check.names = FALSE
  )
  # a: +10 antal (+100 %), b: 0 antal (0 %)
  expect_equal(intern_bas_syss_bransch_nivaer(df, "2026K3", "2025K3", "antal", "fallande"), c("b", "a"))
  expect_equal(intern_bas_syss_bransch_nivaer(df, "2026K3", "2025K3", "procent", "fallande"), c("b", "a"))
})

test_that("sortera_bransch styr ordningen i diagrammet och filnamnet", {
  mocka_scb("TAB3786", kvartal, "kvartal")
  res <- diag_bas_syss_per_bransch_kvartal_jmfr_1ar_tillbaka_scb(
    skriv_diagramfil = FALSE, dela_upp_pa = "ingen", sortera_bransch = "fallande"
  )
  expect_match(names(res), "_sortfall$")
  # jordbruk +80, tillverkning -160, bygg +40: störst överst = sist i nivåerna
  expect_equal(levels(res[[1]]$data$Bransch), c("Tillverkning", "Bygg", "Jord- och skogsbruk"))

  res_stig <- diag_bas_syss_per_bransch_kvartal_jmfr_1ar_tillbaka_scb(
    skriv_diagramfil = FALSE, dela_upp_pa = "ingen", sortera_bransch = "stigande"
  )
  expect_match(names(res_stig), "_sortstig$")
  expect_equal(levels(res_stig[[1]]$data$Bransch), c("Jord- och skogsbruk", "Bygg", "Tillverkning"))
})

test_that("ogiltiga parametervärden ger fel", {
  expect_error(diag_bas_syss_per_bransch_kvartal_jmfr_1ar_tillbaka_scb(skriv_diagramfil = FALSE, forandring = "promille"))
  expect_error(diag_bas_syss_per_bransch_kvartal_jmfr_1ar_tillbaka_scb(skriv_diagramfil = FALSE, sortera_bransch = "slump"))
  expect_error(diag_bas_syss_per_bransch_kvartal_jmfr_1ar_tillbaka_scb(skriv_diagramfil = FALSE, kon_klartext = "alla"),
               "kon_klartext")
})

manader <- c("2025M09", "2025M10", "2026M08", "2026M09")

test_that("månadsfunktionen: samma jämförelse och titel som tidigare, nya parametrar fungerar", {
  mocka_scb("TAB3784", manader, "månad")
  res <- diag_bas_syss_per_bransch_manad_jmfr_1ar_tillbaka_scb(
    skriv_diagramfil = FALSE, returnera_data = TRUE, dela_upp_pa = "ingen", jamfor_antal_manader_bakat = 3
  )
  chart_df <- get("chart_df", envir = .GlobalEnv)
  withr::defer(rm("chart_df", envir = .GlobalEnv))

  expect_match(names(res), "^bas_syss_Dalarna_sep_ar2026_jmfrt_med_sep_ar2025_dagbef_totalt$")
  expect_match(res[[1]]$labels$title, "sep år 2026 jämfört med sep år 2025")
  # diff = senaste minus äldre, positiv där sysselsättningen ökat
  jordbruk <- chart_df[chart_df$Bransch == "Jord- och skogsbruk", ]
  expect_equal(jordbruk$diff, 10 * 3 * 2)
})
