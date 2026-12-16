# Rökningstest: kör varje diag_*()- och karta_*()-funktion i rddiagramkatalog med standardvärden och
# rapporterar vilka som fungerar (OK), fungerar men varnar eller skriver filer (VARNING) och vilka som
# kraschar (FEL), med körtid. Syftet är att upptäcka att en funktion gått sönder när ett API, en tabell eller
# ett paket ändrats, utan att något i repot ändras: ingen exempelbild skrivs och inga diagramfiler sparas.
#
# Körs från vilken mapp som helst, på en maskin som har det funktionerna behöver (internet, G:-enheten,
# databasen, webbläsare för varselfunktionen). Funktioner som kräver något maskinen saknar rapporteras som
# FEL med felmeddelandet, så kör gärna på samma maskin som den schemalagda bildgenereringen.
#   source("packages/rddiagramkatalog/data-raw/smoketest_diagram.R")
#
# Inställningar: sätt variabeln FÖRE source() (alla är valfria):
#   bara_funktioner <- "varsel|bas_syss"    # reguljärt uttryck, eller en vektor med exakta funktionsnamn
#   timeout_per_funktion <- 300             # sekunder per funktion innan den avbryts (standard 300)
#   logg_mapp <- "C:/loggar"                # mapp där resultatet sparas som csv (standard: tillfällig mapp)
#   skicka_till_teams <- TRUE               # skicka en sammanfattning till Teams (kräver rdverktyg::teams_*)
#   teams_typ <- "test"                     # "test" (standard), "produktion" eller "personlig"
#
# Resultatet ligger också kvar i objektet smoketest_resultat (en data.frame) efter körningen.
# Se UNDERHALL.md i paketet för hela arbetsflödet.

if (!exists("bara_funktioner")) bara_funktioner <- NULL
if (!exists("timeout_per_funktion")) timeout_per_funktion <- 300
if (!exists("logg_mapp")) logg_mapp <- NULL
if (!exists("skicka_till_teams")) skicka_till_teams <- FALSE
if (!exists("teams_typ")) teams_typ <- "test"

library(rddiagramkatalog)

starttid <- Sys.time()

funktioner <- sort(grep("^(diag_|karta_gg_|karta_lf_)", getNamespaceExports("rddiagramkatalog"), value = TRUE))
if (!is.null(bara_funktioner)) {
  funktioner <- if (length(bara_funktioner) == 1 && !bara_funktioner %in% funktioner) {
    grep(bara_funktioner, funktioner, value = TRUE)
  } else {
    intersect(funktioner, bara_funktioner)
  }
  if (length(funktioner) == 0) stop("Inga funktioner matchar bara_funktioner.", call. = FALSE)
}

# Allt som skrivs under körningen (utskrifter via utskriftsmapp(), filer i arbetsmappen) hamnar i en
# tillfällig mapp, så att rökningen inte lämnar spår i riktiga mappar. Funktioner som ändå skriver filer
# får statusen VARNING.
kormapp <- file.path(tempdir(), paste0("smoketest_", format(Sys.time(), "%Y%m%d_%H%M%S")))
dir.create(kormapp, recursive = TRUE)
gammalt_wd <- setwd(kormapp)
gamla_options <- options(rdverktyg.utskriftsmapp = kormapp)
on.exit({ setwd(gammalt_wd); options(gamla_options) }, add = TRUE)

cat("Rökningstest av", length(funktioner), "funktioner (timeout", timeout_per_funktion, "sek per funktion).\n\n")

koer_en <- function(fn, nr) {
  cat(sprintf("[%d/%d] %s ... ", nr, length(funktioner), fn))
  f <- get(fn, envir = asNamespace("rddiagramkatalog"))
  argnamn <- names(formals(f))
  anrop <- list()
  # inga filer ska sparas: diagramfiler, leaflet-filer och Excel
  for (a in c("skriv_diagramfil", "skriv_leaflet_fil", "skriv_till_excelfil")) {
    if (a %in% argnamn) anrop[[a]] <- FALSE
  }
  filer_innan <- list.files(kormapp, recursive = TRUE)
  varningar <- character(0)
  start <- Sys.time()

  setTimeLimit(elapsed = timeout_per_funktion, transient = TRUE)
  res <- tryCatch(
    withCallingHandlers({
      ut <- do.call(f, anrop)
      kontrollera_resultat(fn, ut)
      "OK"
    }, warning = function(w) {
      varningar <<- c(varningar, conditionMessage(w))
      invokeRestart("muffleWarning")
    }),
    error = function(e) paste0("FEL: ", conditionMessage(e))
  )
  setTimeLimit(elapsed = Inf)

  sek <- round(as.numeric(difftime(Sys.time(), start, units = "secs")), 1)
  nya_filer <- setdiff(list.files(kormapp, recursive = TRUE), filer_innan)
  status <- if (startsWith(res, "FEL")) "FEL" else if (length(varningar) > 0 || length(nya_filer) > 0) "VARNING" else "OK"
  meddelande <- if (status == "FEL") sub("^FEL: ", "", res) else paste(c(
    if (length(varningar) > 0) paste0(length(varningar), " varning(ar), första: ", substr(varningar[1], 1, 120)),
    if (length(nya_filer) > 0) paste0("skrev fil(er) trots skriv_*=FALSE: ", paste(utils::head(nya_filer, 3), collapse = ", "))
  ), collapse = "; ")
  cat(status, " (", sek, " sek)\n", sep = "")
  data.frame(funktion = fn, status = status, sekunder = sek, meddelande = meddelande, stringsAsFactors = FALSE)
}

# Funktionen ska returnera en namngiven lista vars första element går att visa (konventionen i KONVENTIONER.md)
kontrollera_resultat <- function(fn, ut) {
  if (!is.list(ut) || length(ut) == 0) stop("returnerade inte en lista med minst ett element")
  if (is.null(names(ut)) || any(!nzchar(names(ut)))) stop("returnerade en lista där inte alla element har namn")
  forsta <- ut[[1]]
  if (inherits(forsta, "ggplot")) {
    invisible(ggplot2::ggplot_build(forsta))            # tvingar fram själva ritningen, så att ritfel upptäcks
  } else if (!inherits(forsta, c("leaflet", "htmlwidget"))) {
    stop("första elementet är varken ggplot eller leaflet (", paste(class(forsta), collapse = "/"), ")")
  }
  invisible(TRUE)
}

resultat <- do.call(rbind, lapply(seq_along(funktioner), function(i) koer_en(funktioner[i], i)))
rownames(resultat) <- NULL

# Funktioner som saknar exempelbild (bara om bildmappen går att hitta)
bildmapp <- c(file.path(gammalt_wd, "packages", "rddiagramkatalog", "man", "figures"),
              file.path(gammalt_wd, "man", "figures"),
              system.file("help", "figures", package = "rddiagramkatalog"))
bildmapp <- bildmapp[dir.exists(bildmapp)][1]
saknar_bild <- if (!is.na(bildmapp)) {
  funktioner[!file.exists(file.path(bildmapp, paste0(funktioner, ".png")))]
} else character(0)

slut <- Sys.time()
antal <- table(factor(resultat$status, levels = c("OK", "VARNING", "FEL")))
cat("\n--- Sammanfattning ---\n")
cat(sum(antal), "funktioner på", round(as.numeric(difftime(slut, starttid, units = "mins")), 1), "minuter:",
    antal[["OK"]], "OK,", antal[["VARNING"]], "VARNING,", antal[["FEL"]], "FEL.\n")
if (antal[["FEL"]] > 0) {
  cat("\nFEL:\n")
  fel <- resultat[resultat$status == "FEL", ]
  cat(paste0("  ", fel$funktion, ": ", substr(fel$meddelande, 1, 160)), sep = "\n")
}
if (antal[["VARNING"]] > 0) {
  cat("\nVARNING:\n")
  varn <- resultat[resultat$status == "VARNING", ]
  cat(paste0("  ", varn$funktion, ": ", substr(varn$meddelande, 1, 160)), sep = "\n")
}
if (length(saknar_bild) > 0) {
  cat("\nSaknar exempelbild (", length(saknar_bild), "): ", paste(saknar_bild, collapse = ", "),
      "\n  Skapa dem med data-raw/skapa_exempeldiagram.R\n", sep = "")
}
langsamma <- utils::head(resultat[order(-resultat$sekunder), ], 5)
cat("\nLångsammaste:", paste0(langsamma$funktion, " (", langsamma$sekunder, " s)", collapse = ", "), "\n")

# Resultatet sparas som csv så att körningar går att jämföra över tid
logg_mapp <- logg_mapp %||% tempdir()
dir.create(logg_mapp, showWarnings = FALSE, recursive = TRUE)
csvfil <- file.path(logg_mapp, paste0("smoketest_rddiagramkatalog_", format(starttid, "%Y%m%d_%H%M"), ".csv"))
utils::write.csv(resultat, csvfil, row.names = FALSE, fileEncoding = "UTF-8")
cat("\nResultatet sparat i:", csvfil, "\n")

if (isTRUE(skicka_till_teams)) {
  rader <- c(
    paste0(antal[["OK"]], " OK, ", antal[["VARNING"]], " varning, ", antal[["FEL"]], " fel av ", sum(antal), " funktioner"),
    if (antal[["FEL"]] > 0) paste0("FEL: ", paste(utils::head(resultat$funktion[resultat$status == "FEL"], 15), collapse = ", ")),
    if (length(saknar_bild) > 0) paste0(length(saknar_bild), " funktioner saknar exempelbild")
  )
  rdverktyg::teams_skicka_kort("Rökningstest rddiagramkatalog", rader, lyckad = antal[["FEL"]] == 0, typ = teams_typ)
}

smoketest_resultat <- resultat
invisible(resultat)
