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

# Region Dalarnas branschindelning (samma som i diag_bas_syss_per_bransch_*_jmfr_1ar_tillbaka_scb(): 15
# branscher, hämtade ur branschnyckeln i github-repot depot) för varselstatistikens SNI-avdelningar.
# Branschnyckeln är skriven för SNI 2007; SNI 2025 (från januari 2026) har andra bokstäver från K och
# framåt, så de översätts här till samma branschgrupper. Eftersom grupperna är desamma före och efter
# bytet går alla tolv månader att slå ihop även över SNI-bytet (några enstaka verksamheter har flyttat
# mellan avdelningar och påverkar därför grupperna marginellt).
intern_varsel_sni_till_br15 <- list(
  "SNI 2007" = c(A = "A", B = "B+C", C = "B+C", D = "D+E", E = "D+E", F = "F", G = "G", H = "H", I = "I",
                 J = "J", K = "K", L = "L", M = "M+N", N = "M+N", O = "O", P = "P", Q = "Q",
                 R = "R+S+T+U", S = "R+S+T+U", T = "R+S+T+U", U = "R+S+T+U", X = "0"),
  "SNI 2025" = c(A = "A", B = "B+C", C = "B+C", D = "D+E", E = "D+E", F = "F", G = "G", H = "H", I = "I",
                 J = "J", K = "J", L = "K", M = "L", N = "M+N", O = "M+N", P = "O", Q = "P", R = "Q",
                 S = "R+S+T+U", T = "R+S+T+U", U = "R+S+T+U", X = "0")
)

# Byter ut kolumnerna sni_kod och bransch mot Region Dalarnas branschkod (Br15kod) och branschnamn.
# Avdelningar som saknas i översättningen blir "Okänt".
#' @noRd
intern_varsel_bransch_rd <- function(df) {
  nyckel <- intern_hamta_branschnyckel() |>
    dplyr::distinct(Br15kod, Bransch)
  version <- ifelse(df$sni_version == "SNI 2025", "SNI 2025", "SNI 2007")
  br15 <- vapply(seq_len(nrow(df)), function(i) {
    kod <- intern_varsel_sni_till_br15[[version[i]]][df$sni_kod[i]]
    if (is.na(kod)) "0" else unname(kod)
  }, character(1))
  df$sni_kod <- br15
  df$bransch <- nyckel$Bransch[match(br15, nyckel$Br15kod)]
  df$bransch[is.na(df$bransch)] <- "Okänt"
  df
}

# TRUE om ett diagrams data saknas helt eller bara består av nollor/NA (diagrammet blir då tomt).
#' @noRd
intern_varsel_ar_tomt <- function(df, kolumn) {
  nrow(df) == 0 || sum(abs(df[[kolumn]]), na.rm = TRUE) == 0
}
