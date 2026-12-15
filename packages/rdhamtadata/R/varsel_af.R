# Varsel per län och näringsgren (antal personer berörda av varsel om uppsägning) från
# Arbetsförmedlingens Statistikverktyg.
#
# Statistikverktyget är en Angular-app (Digi-komponenter) utan dokumenterat API, och Excelfilerna på
# AF:s sida för tidigare statistik uppdaterades bara t.o.m. mars 2026. Datat hämtas därför ur verktygets
# egen exportfunktion ("Ladda ner tabell" som CSV) med webbläsarstyrning (paketet skrapa), utifrån en
# sparad "Länk till urval" med alla län, alla näringsgrenar och alla månader. Själva CSV-tolkningen
# fungerar också på en fil som laddats ner manuellt (argumentet `fil`).
#
# Förutsättningar för den automatiska hämtningen: paketen skrapa och selenider samt Edge eller Chrome
# (se hjälpsidan för skrapa). OBS: skrapas hjälpfunktioner för klick och fält är avsiktligt inte
# använda för dialogens fält: Statistikverktyget slumpar id:n (digi-form-select-xxxxx) vid varje
# laddning och har dolda dubblettkopior av dialogen, så fälten hittas via synlig etikett och
# knapparna via synlig text och knappvariant.

varsel_af_standard_url <- "https://arbetsformedlingen.se/statistik/statistikverktyget/varsel-lansniva?pin=02aa3543-a1c8-461b-a4d6-9d23e035ba22"

varsel_af_cache <- new.env(parent = emptyenv())

#' Rensa cachen för varselstatistik
#'
#' [hamta_varsel_lan_af()] sparar den inlästa tabellen under sessionen så att den inte hämtas om
#' för varje anrop. Funktionen tömmer cachen så att nästa anrop hämtar eller läser om.
#'
#' @return `NULL`, osynligt.
#' @export
varsel_af_rensa_cache <- function() {
  rm(list = ls(varsel_af_cache), envir = varsel_af_cache)
  invisible(NULL)
}

# Kör ett JS-uttryck och kräver svaret "ok" (annars ett begripligt fel).
varsel_af_js_ok <- function(skrap, js, beskrivning) {
  res <- skrapa::kor_js(skrap, js)
  if (!identical(res, "ok")) {
    stop("Statistikverktyget: ", beskrivning, " (svar: ", res, ")", call. = FALSE)
  }
  invisible(TRUE)
}

# Klickar på en SYNLIG knapp med exakt text och viss variant (primary/secondary). Sidan har två
# knappar som heter "Ladda ner tabell": den sekundära i verktygsraden (öppnar dialogen) och den primära
# i dialogen (startar nedladdningen).
varsel_af_klicka_knapp <- function(skrap, text, variant) {
  varsel_af_js_ok(skrap, sprintf(
    "(() => { const k = [...document.querySelectorAll('button')].filter(b => b.offsetParent !== null && b.innerText.trim() === '%s' && b.className.includes('variation-%s')); if (k.length === 0) return 'saknas'; k[0].click(); return 'ok'; })()",
    text, variant
  ), sprintf("hittade ingen synlig knapp '%s' (%s)", text, variant))
}

# Sätter ett fält i exportdialogen, funnet via sin synliga etikett (dialogen finns i två kopior, en dold).
varsel_af_satt_falt <- function(skrap, etikett, varde, typ = c("text", "select", "checkbox")) {
  typ <- match.arg(typ)
  tagg <- c(text = "input[type=text]", select = "select", checkbox = "input[type=checkbox]")[[typ]]
  atgard <- if (typ == "checkbox") {
    sprintf("if (e.checked !== %s) e.click();", tolower(as.character(varde)))
  } else {
    sprintf("e.value = '%s'; e.dispatchEvent(new Event('input', {bubbles: true})); e.dispatchEvent(new Event('change', {bubbles: true}));", varde)
  }
  varsel_af_js_ok(skrap, sprintf(
    "(() => { const e = [...document.querySelectorAll('app-export %s')].find(x => x.offsetParent !== null && ((x.closest('digi-form-input, digi-form-select, digi-form-checkbox')||{}).innerText||'').includes('%s')); if (!e) return 'saknas'; %s return 'ok'; })()",
    tagg, etikett, atgard
  ), sprintf("hittade inget synligt f\u00e4lt med etiketten '%s'", etikett))
}

# Hämtar CSV-filen ur Statistikverktyget med en webbläsare. Returnerar sökvägen till den nedladdade filen.
varsel_af_hamta_fil <- function(url, nedladdningsmapp, headless = TRUE, timeout = 120) {
  for (paket in c("skrapa", "selenider")) {
    if (!requireNamespace(paket, quietly = TRUE)) {
      stop("Paketet ", paket, " kr\u00e4vs f\u00f6r att h\u00e4mta varselstatistik fr\u00e5n Statistikverktyget. ",
           "Installera det (pak::pak(\"FaluPeppe/skrapa\")) eller ange en redan nedladdad fil med `fil`.",
           call. = FALSE)
    }
  }
  dir.create(nedladdningsmapp, showWarnings = FALSE, recursive = TRUE)
  skrap <- skrapa::starta_skrapsession(headless = headless)
  on.exit(skrapa::stang_skrapsession(skrap), add = TRUE)

  selenider::open_url(url, session = skrap$session)
  skrapa::vanta_pa_js(skrap, "document.readyState === 'complete'", timeout = timeout)

  # Kakbanner: välj de nödvändiga (minst data)
  skrapa::kor_js(skrap, "(() => { const k = document.getElementById('afCookieDecline'); if (k && k.offsetParent !== null) k.click(); return 'ok'; })()")

  skrapa::vanta_pa_js(skrap, "[...document.querySelectorAll('button')].some(b => b.offsetParent !== null && b.innerText.trim() === 'Ladda ner tabell')", timeout = timeout)
  # Det sparade urvalet läggs på EFTER att tabellen först ritats: knappen heter först "Filter" och sedan
  # "Filter (4)". Exporterar man innan dess svarar sidan "Gör minst ett filterval för att kunna exportera
  # tabell" och ingen nedladdning startar.
  skrapa::vanta_pa_js(skrap, "[...document.querySelectorAll('button')].some(b => b.offsetParent !== null && /^Filter \\(\\d+\\)$/.test(b.innerText.trim()))", timeout = timeout)
  skrapa::vanta_pa_stabil_dom(skrap)

  varsel_af_klicka_knapp(skrap, "Ladda ner tabell", "secondary")
  skrapa::vanta_pa_js(skrap, "[...document.querySelectorAll('app-export select')].some(x => x.offsetParent !== null)", timeout = timeout)
  if (isTRUE(skrapa::kor_js(skrap, "document.body.innerText.includes('G\u00f6r minst ett filterval')"))) {
    stop("Statistikverktyget: urvalet saknar filter, s\u00e5 tabellen kan inte exporteras. Kontrollera l\u00e4nken till urvalet.", call. = FALSE)
  }
  varsel_af_satt_falt(skrap, "Filnamn", "varsel", "text")
  varsel_af_satt_falt(skrap, "Filformat", "csv", "select")

  skrapa::hamta_nedladdning(
    skrap,
    trigger = function() varsel_af_klicka_knapp(skrap, "Ladda ner tabell", "primary"),
    nedladdningsmapp = normalizePath(nedladdningsmapp, winslash = "/", mustWork = FALSE),
    monster = "\\.(csv|xlsb)$",
    timeout = timeout
  )
}

# Läser en CSV från Statistikverktyget (UTF-8 med BOM, kommentarrader som börjar med # sist i filen och en
# summeringsrad "Totalt") till en tidy tibble. Riket läggs till av hamta_varsel_lan_af().
varsel_af_lasa_csv <- function(fil) {
  if (!file.exists(fil)) stop("Filen finns inte: ", fil, call. = FALSE)
  rad <- suppressWarnings(readr::read_csv(
    fil, comment = "#", col_types = readr::cols(.default = readr::col_character()),
    locale = readr::locale(encoding = "UTF-8"), progress = FALSE, show_col_types = FALSE
  ))
  if (ncol(rad) != 5) {
    stop("Ov\u00e4ntat format p\u00e5 varselfilen: f\u00f6rv\u00e4ntade 5 kolumner (\u00e5r, period, l\u00e4n, n\u00e4ringsgren, antal) men fick ",
         ncol(rad), ".", call. = FALSE)
  }
  names(rad) <- c("ar", "period", "lan", "bransch_text", "antal")
  # summeringsraden "Totalt" saknar period och ska inte vara med
  rad <- rad[!is.na(rad$period) & nzchar(rad$period), ]
  if (nrow(rad) == 0) stop("Varselfilen inneh\u00e5ller inga datarader.", call. = FALSE)

  tibble::tibble(
    ar = as.integer(rad$ar),
    manad = as.Date(paste0(rad$period, "-01")),
    period = rad$period,
    regionkod = stringr::str_extract(rad$lan, "^\\d+"),
    region = stringr::str_squish(stringr::str_remove(rad$lan, "^\\d+\\s*-\\s*")),
    # SNI 2025 infördes i januari 2026: bokstäverna betyder då delvis andra branscher än i SNI 2007
    sni_version = ifelse(rad$period >= "2026-01", "SNI 2025", "SNI 2007"),
    sni_kod = stringr::str_extract(rad$bransch_text, "^[A-Z]+"),
    bransch = stringr::str_squish(stringr::str_remove(rad$bransch_text, "^[A-Z]+\\s*-\\s*")),
    antal = as.integer(rad$antal)
  )
}

# Riket = summan av alla län plus "Ingen uppgift" (verifierat mot AF:s Excelfil: stämmer för 194 av 195
# månader 2010-01 till 2026-03; en månad, 2012-12, skiljer 8 personer). Utan "Ingen uppgift" stämmer
# bara 176 av 195, så posten måste vara med.
varsel_af_lagg_till_riket <- function(df) {
  riket <- df |>
    dplyr::group_by(.data$ar, .data$manad, .data$period, .data$sni_version, .data$sni_kod, .data$bransch) |>
    dplyr::summarise(antal = sum(.data$antal, na.rm = TRUE), .groups = "drop") |>
    dplyr::mutate(regionkod = "00", region = "Riket")
  dplyr::bind_rows(df, riket[, names(df)]) |>
    dplyr::arrange(.data$manad, .data$regionkod, .data$sni_kod)
}

#' Hämta varsel per län, månad och näringsgren från Arbetsförmedlingen
#'
#' Antal personer berörda av varsel om uppsägning per län, månad och näringsgren (avdelning), från
#' Arbetsförmedlingens Statistikverktyg. Varsel räknas i det län där arbetsgivaren har sitt huvudkontor,
#' inte där de berörda arbetar.
#'
#' Statistikverktyget saknar API och Excelfilerna på AF:s webbplats uppdaterades bara till och med mars
#' 2026. Datat hämtas därför ur verktygets exportfunktion med en webbläsare (paketet skrapa, som kräver
#' Edge eller Chrome), utifrån en sparad "Länk till urval" med alla län, näringsgrenar och månader. Tabellen
#' sparas under sessionen (se [varsel_af_rensa_cache()]). Alternativt kan en CSV-fil som laddats ner
#' manuellt ur verktyget anges med `fil`.
#'
#' **Riket** läggs till som `regionkod = "00"`: summan av alla län och "Ingen uppgift" (`regionkod = "99"`).
#' Det stämmer med AF:s egen riksserie för 194 av 195 jämförda månader (en månad, 2012-12, skiljer
#' 8 personer).
#'
#' **Näringsgrenar:** SNI 2025 infördes i januari 2026, och bokstavskoderna betyder delvis andra branscher
#' än i SNI 2007 (t.ex. `K` är finans i SNI 2007 men telekom/IT i SNI 2025). Kolumnen `sni_version` anger
#' vilken indelning raden tillhör. Summerat över näringsgrenar (totalt per län) påverkas inte.
#'
#' @param fil Sökväg till en CSV-fil som laddats ner ur Statistikverktyget ("Ladda ner tabell", format CSV).
#'   `NULL` (standard) = hämta automatiskt.
#' @param url_urval "Länk till urval" i Statistikverktyget (alla län, alla näringsgrenar, alla månader). Standard
#'   är Samhällsanalys sparade urval; kan också sättas med `options(rdhamtadata.varsel_url = ...)`.
#' @param hamta_ny `TRUE` = hoppa över sessionens cache och läs eller hämta om.
#' @param nedladdningsmapp Mapp dit filen laddas ner vid automatisk hämtning. Standard är en tillfällig mapp.
#' @param headless `FALSE` visar webbläsarfönstret vid automatisk hämtning (för felsökning).
#' @param timeout Max antal sekunder per väntesteg vid automatisk hämtning.
#'
#' @return En tibble med `ar`, `manad` (datum, första dagen i månaden), `period` (`"2026-03"`), `regionkod`,
#'   `region`, `sni_version`, `sni_kod`, `bransch` och `antal` (personer berörda av varsel).
#' @examples
#' \dontrun{
#' varsel <- hamta_varsel_lan_af()
#' varsel[varsel$region == "Dalarnas län" & varsel$period == "2026-03", ]
#' # från en manuellt nedladdad fil:
#' varsel <- hamta_varsel_lan_af(fil = "arbetsformedlingen_varsel_länsnivå.csv")
#' }
#' @export
hamta_varsel_lan_af <- function(fil = NULL,
                                url_urval = getOption("rdhamtadata.varsel_url", varsel_af_standard_url),
                                hamta_ny = FALSE,
                                nedladdningsmapp = file.path(tempdir(), "af_varsel"),
                                headless = TRUE,
                                timeout = 120) {
  nyckel <- if (is.null(fil)) paste0("url:", url_urval) else paste0("fil:", normalizePath(fil, mustWork = FALSE))
  if (!hamta_ny && exists(nyckel, envir = varsel_af_cache, inherits = FALSE)) {
    return(get(nyckel, envir = varsel_af_cache, inherits = FALSE))
  }

  if (is.null(fil)) {
    message("H\u00e4mtar varselstatistik fr\u00e5n Arbetsf\u00f6rmedlingens Statistikverktyg (tar ett tag)...")
    fil <- varsel_af_hamta_fil(url_urval, nedladdningsmapp, headless = headless, timeout = timeout)
  }

  df <- varsel_af_lagg_till_riket(varsel_af_lasa_csv(fil))
  assign(nyckel, df, envir = varsel_af_cache)
  df
}
