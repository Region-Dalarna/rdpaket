# Automatiska kontroller av konventionerna i KONVENTIONER.md för alla exporterade diagramfunktioner.
# Funktionerna körs inte (de hämtar data från API:er); det är namn, parametrar och kod som granskas.
#
# De kända undantagen nedan är äldre funktioner som ännu inte följer konventionen. Listorna ska bara
# bli kortare: en NY funktion som bryter mot en regel ger ett testfel. Tas ett undantag bort ur
# funktionen ska det också tas bort ur listan (testet säger till).

diagramfunktioner <- function() {
  sort(grep("^(diag_|karta_gg_|karta_lf_)", getNamespaceExports("rddiagramkatalog"), value = TRUE))
}

funktion <- function(namn) get(namn, envir = asNamespace("rddiagramkatalog"))

# Namnet följer helt gemener med understreck (diag_BNP_forandring_SCB är ett äldre namn).
kanda_namnundantag <- c("diag_BNP_forandring_SCB")

# Funktioner med parametrar utan standardvärde (konventionen: allt ska gå att köra utan argument).
# "..." räknas inte: det är ett vidarebefordrande argument.
kanda_utan_standardvarde <- character(0)

# Funktioner som anropar source() mot externa repon, eller install.packages() (ska bort enligt konventionen).
kanda_source <- c("diag_branschbredd_kolada", "diag_konjunkturbarometern_konj", "diag_konkurser_ar_tva",
                  "diag_konkurser_manad_tva", "diag_nystartade_konkurser_kolada", "diag_nystartade_tva")
kanda_install_packages <- c("diag_sjalvskattad_halsa_aldersgrupper_riket_fohm",
                            "diag_sjalvskattad_halsa_kon_lan_fohm",
                            "diag_sjalvskattad_halsa_kon_lan_kommun_fohm",
                            "diag_sociala_rel_sjalvskattad_halsa_fohm")

test_that("det finns diagramfunktioner att granska", {
  expect_gt(length(diagramfunktioner()), 100)
})

test_that("funktionsnamn är helt gemener med understreck", {
  fel <- setdiff(grep("^(diag|karta_gg|karta_lf)_[a-z0-9_]+$", diagramfunktioner(), value = TRUE, invert = TRUE),
                 kanda_namnundantag)
  expect_equal(fel, character(0))
  # undantagen ska finnas kvar, annars tas de bort ur listan
  expect_true(all(kanda_namnundantag %in% diagramfunktioner()))
})

test_that("alla parametrar har standardvärden (funktionen går att köra utan argument)", {
  saknar <- vapply(diagramfunktioner(), function(f) {
    a <- formals(funktion(f))
    a <- a[names(a) != "..."]
    any(vapply(a, function(x) is.symbol(x) && identical(as.character(x), ""), logical(1)))
  }, logical(1))
  expect_equal(setdiff(names(saknar)[saknar], kanda_utan_standardvarde), character(0))
})

test_that("inga library(), require(), pacman::p_load() eller setwd() i diagramfunktionerna", {
  forbjudna <- c("library", "require", "p_load", "setwd")
  traffar <- Filter(function(f) length(intersect(all.names(body(funktion(f))), forbjudna)) > 0, diagramfunktioner())
  expect_equal(traffar, character(0))
})

test_that("inget source() mot externa repon i diagramfunktionerna (förutom kända äldre fall)", {
  traffar <- Filter(function(f) "source" %in% all.names(body(funktion(f))), diagramfunktioner())
  expect_equal(setdiff(traffar, kanda_source), character(0))
  expect_equal(setdiff(kanda_source, traffar), character(0))   # ta bort från listan när det är åtgärdat
})

test_that("inget install.packages() i diagramfunktionerna (förutom kända äldre fall)", {
  traffar <- Filter(function(f) "install.packages" %in% all.names(body(funktion(f))), diagramfunktioner())
  expect_equal(setdiff(traffar, kanda_install_packages), character(0))
  expect_equal(setdiff(kanda_install_packages, traffar), character(0))
})
