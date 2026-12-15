# Hjälpfunktioner för diag_varsel_lan_af().

intern_varsel_manadnamn <- c("januari", "februari", "mars", "april", "maj", "juni", "juli", "augusti",
                             "september", "oktober", "november", "december")

# Tolkar "9999" (senaste), "2026-05" eller "202605" till en Date (första dagen i månaden). Månaden måste
# finnas i manader, utom när maste_finnas = FALSE (t.ex. starten på en tidsserie, som då helt enkelt börjar
# vid första månaden i datat). Stoppar med ett tydligt fel om texten inte går att tolka.
#' @noRd
intern_varsel_tolka_manad <- function(kod, manader, maste_finnas = TRUE) {
  kod <- as.character(kod)[1]
  if (identical(kod, "9999")) return(max(manader))
  m <- as.Date(paste0(sub("^(\\d{4})-?(\\d{2})$", "\\1-\\2", kod), "-01"), optional = TRUE)
  if (is.na(m)) {
    stop("Kan inte tolka månaden \"", kod, "\". Ange t.ex. \"2026-05\", \"202605\" eller \"9999\" (senaste).", call. = FALSE)
  }
  if (maste_finnas && !m %in% manader) {
    stop("Månaden ", format(m, "%Y-%m"), " finns inte i datat (", format(min(manader), "%Y-%m"), " till ",
         format(max(manader), "%Y-%m"), ").", call. = FALSE)
  }
  m
}

# "mars 2026" (eller "mar 2026" med kort = TRUE)
#' @noRd
intern_varsel_manadtext <- function(manad, kort = FALSE) {
  namn <- intern_varsel_manadnamn[as.integer(format(manad, "%m"))]
  if (kort) namn <- substr(namn, 1, 3)
  paste(namn, format(manad, "%Y"))
}

# "dec 2025 till nov 2026"
#' @noRd
intern_varsel_intervalltext <- function(manader) {
  manader <- sort(manader)
  paste0(intern_varsel_manadtext(manader[1], kort = TRUE), " till ",
         intern_varsel_manadtext(manader[length(manader)], kort = TRUE))
}

# " i Dalarna" (riket: " i riket")
#' @noRd
intern_varsel_i_region <- function(kod, namn) {
  if (identical(kod, "00")) " i riket" else paste0(" i ", namn)
}

# "Västra Götaland" -> "vastragotaland" (för filnamn)
#' @noRd
intern_varsel_filnamnsdel <- function(namn) {
  gsub("[^a-z0-9]", "", chartr("åäö", "aao", tolower(namn)))
}
