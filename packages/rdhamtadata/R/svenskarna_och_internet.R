# Internetstiftelsens "Svenskarna och internet": tabellbilagan (Excel) inläst till en lång tibble.
#
# Filens struktur: varje flik innehåller många frågetabeller under varandra.
# Varje tabell består av:
#   rad -1: "Bas: <bas>\n<fråga>" (bakgrundsfrågorna sist saknar "Bas:")
#   rad  0: "Cellinnehåll: ..." + grupprubriker (KÖN:, GENERATION: ...)
#   rad  1: kolumnrubriker (Totalt, Man, Kvinna, ...)
#   rad 2+: "Antal (o)viktade intervjuer" + svarsalternativ med andelar
# Signifikans finns bara som cellfärg (grönt = signifikant högre än totalen, rött = signifikant lägre),
# därför används tidyxl i stället för readxl.

#' Hämta Svenskarna och internet (Internetstiftelsen)
#'
#' Läser in tabellbilagan till Internetstiftelsens årliga undersökning *Svenskarna och internet* (Excel) till
#' en lång tibble med en rad per fråga, svarsalternativ och redovisningsgrupp.
#'
#' **Källa:** Internetstiftelsen, *Svenskarna och internet* (årlig undersökning av svenskarnas vanor och
#' attityder kring internet), tabellbilagan, <https://svenskarnaochinternet.se>. Excelfilen laddas ner från
#' sajten (eller anges lokalt med `fil`). Citera Internetstiftelsen och utgivningsår, och kontrollera
#' stiftelsens villkor för återanvändning av materialet.
#'
#' **Uppdatera varje år:** standardlänken (`url`) pekar på ett visst års tabellbilaga. Nya utgåvor får en ny
#' länk, så ange `url` (eller `fil`) för en annan utgåva. Funktionen förutsätter tabellbilagans uppbyggnad
#' (se Detaljer); ändras den kan tolkningen behöva ses över.
#'
#' @details Varje flik innehåller många frågetabeller under varandra. Andelar är *bråk* (0-1), inte procent,
#' till skillnad från t.ex. [hamta_betalningsvanor_riksbanken()]. Signifikans (jämfört med totalen) finns
#' bara som cellfärg i Excel och läses därför ur cellformaten: grönt = signifikant högre, rött = signifikant
#' lägre. Kolumner där alla värden är 0 redovisas inte (för liten bas enligt tabellbeskrivningen) och
#' markeras med `ej_redovisad`. Nettorader (`netto = TRUE`) är summeringar av andra svarsalternativ och ska
#' undantas när man summerar.
#'
#' @param ar `NULL` (standard) läser bara `url`/`fil`, precis som tidigare - alltså ett enda år, utan
#'   kolumnerna `fil`/`rapport`/`ar`/`delfraga` i returvärdet. Anges `ar` i stället (ett årtal, flera
#'   årtal, eller `"alla"` för alla tillgängliga år) läses i stället ur ett inbyggt register över
#'   kända tabellbilagor 2013-2026 (med `ladda_ner_igen` och Wayback Machine som reserv för döda
#'   länkar), och resultatet binds ihop till en lång tibble med `fil`/`rapport`/`ar`/`delfraga`
#'   tillagda. `url` och `fil` ignoreras då. 2014 saknar egen kärndata (bara Pensionärerna och
#'   Eleverna gavs ut det året) - ange `rapport = "alla"` för att få med det året. Eleverna och
#'   internet 2014 är diagramunderlag med flera diagram per flik och läses efter bästa förmåga
#'   (`fraga` är diagrammets rubrik, `tabell_nr` diagrammets ordning i fliken); fliken 2.6, där
#'   åren står nedåt, ingår inte. Skolbarnen och internet 2018 läses med elevålder
#'   (`grupp = "ELEVÅLDER"`) och kön som kolumner.
#' @param rapport Bara relevant när `ar` anges. `"karna"` (standard) ger bara den årliga
#'   huvudundersökningen *Svenskarna och internet*, utan Barnen/Eleverna/Pensionärerna/Skolbarnen
#'   (egna undersökningar för andra åldersgrupper), valspecialer och engångsstudier (AI, källkritik,
#'   digitalt utanförskap, sociala medier efter döden). `"alla"` tar med allt.
#' @param url Adress till tabellbilagan (Excel). Standard är 2026 års utgåva. Ignoreras om `ar` anges.
#' @param fil Sökväg till en redan nedladdad tabellbilaga. Då används inte `url`. Ignoreras om `ar` anges.
#' @param mapp Mapp där filen (eller, med `ar` angivet, filerna) sparas. Standard (`NULL`) är en
#'   bestående cachemapp i din användarprofil (`tools::R_user_dir("rdhamtadata", "cache")`), så att
#'   samma fil inte hämtas från internet om och om igen. Du kan peka ut en egen mapp, t.ex. på G:, och
#'   lägga filer dit för hand (t.ex. de som bara finns kvar på Wayback Machine). Mappen innehåller
#'   även loggen `_filinfo.rds` med var och när varje fil hämtades.
#' @param ladda_ner_igen `TRUE` laddar ner alla filer på nytt, även om de finns i `mapp`.
#' @param kontrollera_uppdatering `TRUE` (standard) frågar webbservern (ett litet HEAD-anrop, utan
#'   nedladdning) om filen har ändrats sedan den hämtades - ETag, senast ändrad och storlek - och
#'   hämtar bara om den har det. `FALSE` använder alltid den lokala filen utan att fråga. Filer som
#'   lagts i `mapp` för hand och filer från Wayback Machine kontrolleras aldrig. Utan nätverk
#'   används den lokala filen.
#' @param hoppa_over_flikar Reguljärt uttryck för flikar utan data som hoppas över. Ignoreras om `ar` anges.
#' @param signifikans_farg Namngiven teckenvektor som översätter cellens fyllnadsfärg (ARGB-kod) till
#'   signifikans (`"hogre"`/`"lagre"`). Ändras bara om filens färger skiljer sig. Ignoreras om `ar` anges.
#'
#' @return En tibble med `flik`, `tabell_nr`, `bas` (vilka som frågan gäller), `fraga`, `rad`
#'   (svarsalternativ), `netto`, `kon`, `grupp` (redovisningsvariabel, t.ex. generation), `kolumn`
#'   (redovisningsgrupp), `varde`, `matt` (`"andel"` eller `"medelvarde"`), `signifikans`
#'   (`"hogre"`, `"lagre"`, `"ej_signifikant"`), `ej_redovisad`, `n_viktat`, `n_oviktat` (antal intervjuer i
#'   kolumnen), `rad_nr` och `kol_nr` (cellens plats i Excel, för felsökning). Anges `ar` tillkommer
#'   `fil`, `rapport`, `ar` (först i tabellen) och `delfraga` (efter `fraga`) - frågebatterier (samma
#'   fråga för flera påståenden) får då en rad per påstående i stället för att klumpas ihop.
#' @examples
#' \dontrun{
#' soi <- hamta_svenskarna_och_internet_internetstiftelsen()
#' hamta_svenskarna_och_internet_internetstiftelsen(fil = "tabellbilaga.xlsx")
#'
#' # Flera år, bara huvudundersökningen (standard):
#' hamta_svenskarna_och_internet_internetstiftelsen(ar = 2020:2026)
#' # Ett enskilt äldre år:
#' hamta_svenskarna_och_internet_internetstiftelsen(ar = 2017)
#' # Alla år och alla rapporter (inkl. Barnen/Eleverna/Pensionärerna/valspecialer m.m.):
#' hamta_svenskarna_och_internet_internetstiftelsen(ar = "alla", rapport = "alla")
#' }
#' @export
hamta_svenskarna_och_internet_internetstiftelsen <- function(
    ar = NULL,
    rapport = c("karna", "alla"),
    url = "https://svenskarnaochinternet.se/app/uploads/2026/09/tabellbilaga-svenskarna-och-internet-2026-Final.xlsx",
    fil = NULL,
    mapp = NULL,
    ladda_ner_igen = FALSE,
    kontrollera_uppdatering = TRUE,
    hoppa_over_flikar = "Tabellbeskrivning",
    signifikans_farg = c("FFB1CF72" = "hogre", "FFF06B50" = "lagre")
) {
  rapport <- match.arg(rapport)
  if (is.null(mapp)) mapp <- soi_cache_mapp()

  if (!is.null(ar)) {
    return(intern_soi_las_flera_ar(intern_soi_tolka_ar(ar, rapport), rapport, mapp, ladda_ner_igen, kontrollera_uppdatering))
  }

  if (is.null(fil)) {
    dir.create(mapp, showWarnings = FALSE, recursive = TRUE)
    fil <- file.path(mapp, basename(url))
    hamtad <- soi_hamta_fil(url, fil, ladda_ner_igen = ladda_ner_igen, kontrollera_uppdatering = kontrollera_uppdatering)
    if (is.na(hamtad)) stop("Nedladdningen misslyckades: ", url, call. = FALSE)
  } else if (!file.exists(fil)) {
    stop("Filen finns inte: ", fil, call. = FALSE)
  }

  flikar <- setdiff(tidyxl::xlsx_sheet_names(fil), hoppa_over_flikar)

  # Fyllnadsfärg per formatid -> signifikans
  fargkod <- tidyxl::xlsx_formats(fil)$local$fill$patternFill$fgColor$rgb

  celler <- tidyxl::xlsx_cells(fil, sheets = flikar) |>
    dplyr::filter(!.data$is_blank, is.na(.data$character) | .data$character != "") |>
    dplyr::select(flik = "sheet", "row", "col", "data_type", "character", "numeric", "local_format_id")

  soi_tolka(celler, fargkod = fargkod, signifikans_farg = signifikans_farg)
}

# ---- Hjälpfunktioner ----

# ---- Lokal cache ----
#
# Filerna sparas i `mapp` (standard: en bestående cachemapp i användarens profil, se
# soi_cache_mapp()) tillsammans med en liten logg, `_filinfo.rds`, som för varje fil anger var den
# hämtades, när, och vad webbservern då uppgav om den (ETag, Last-Modified, storlek). Vid nästa
# anrop frågar vi servern med ett HEAD-anrop (utan att ladda ner filen) och hämtar bara om något
# av det har ändrats. Filer som lagts dit för hand (ingen loggpost) och filer som hämtats från
# Wayback Machine (oföränderliga) kontrolleras inte alls. Utan nätverk används den lokala filen.

#' @noRd
soi_cache_mapp <- function() {
  file.path(tools::R_user_dir("rdhamtadata", "cache"), "svenskarna_och_internet")
}

#' @noRd
soi_filinfo_sokvag <- function(mapp) file.path(mapp, "_filinfo.rds")

#' @noRd
soi_las_filinfo <- function(mapp) {
  tom <- tibble::tibble(filnamn = character(), url = character(), kalla = character(),
                        etag = character(), last_modified = character(), storlek = character(),
                        hamtad = as.POSIXct(character()))
  sokvag <- soi_filinfo_sokvag(mapp)
  if (!file.exists(sokvag)) return(tom)
  tryCatch(readRDS(sokvag), error = function(e) tom)
}

#' @noRd
soi_spara_filinfo <- function(mapp, rad) {
  info <- soi_las_filinfo(mapp)
  info <- dplyr::bind_rows(dplyr::filter(info, filnamn != rad$filnamn), rad)
  tryCatch(saveRDS(info, soi_filinfo_sokvag(mapp)), error = function(e) NULL)
  invisible(info)
}

# Rubriker ur ett svar som bara text (saknade rubriker blir NA)
#' @noRd
soi_rubriker <- function(svar) {
  hamta <- function(namn) {
    v <- tryCatch(httr2::resp_header(svar, namn), error = function(e) NULL)
    if (is.null(v)) NA_character_ else as.character(v)
  }
  list(etag = hamta("ETag"), last_modified = hamta("Last-Modified"), storlek = hamta("Content-Length"))
}

# Laddar ner `url` till `fil` och returnerar serverns rubriker (NULL om det misslyckades).
#' @noRd
soi_ladda_ner_till <- function(url, fil) {
  svar <- tryCatch(
    httr2::request(url) |>
      httr2::req_timeout(300) |>
      # Wayback Machine svarar ibland med 503 (överbelastad) - försök några gånger
      httr2::req_retry(max_tries = 3, backoff = \(i) 2 * i) |>
      httr2::req_perform(path = fil),
    error = function(e) NULL
  )
  if (is.null(svar)) NULL else soi_rubriker(svar)
}

# Frågar servern om filen utan att ladda ner den. NULL om servern inte svarar.
#' @noRd
soi_fjarrinfo <- function(url) {
  tryCatch({
    svar <- httr2::request(url) |>
      httr2::req_method("HEAD") |>
      httr2::req_timeout(15) |>
      httr2::req_perform()
    soi_rubriker(svar)
  }, error = function(e) NULL)
}

# Samma fil? ETag är säkrast; annars Last-Modified + storlek. Om servern inte anger något av det
# kan vi inte se skillnad och anser filen oförändrad.
#' @noRd
soi_samma_fil <- function(lagrad, fjarr) {
  lika <- function(a, b) !is.na(a) && !is.na(b) && identical(a, b)
  if (!is.na(fjarr$etag) && !is.na(lagrad$etag)) return(lika(lagrad$etag, fjarr$etag))
  jamforbara <- c(!is.na(fjarr$last_modified) && !is.na(lagrad$last_modified),
                  !is.na(fjarr$storlek) && !is.na(lagrad$storlek))
  if (!any(jamforbara)) return(TRUE)
  (!jamforbara[1] || lika(lagrad$last_modified, fjarr$last_modified)) &&
    (!jamforbara[2] || lika(lagrad$storlek, fjarr$storlek))
}

# Hämtar `url` till `fil` via cachen. Returnerar sökvägen, eller NA om filen inte gick att få
# (varken från url eller reserv_url).
#' @noRd
soi_hamta_fil <- function(url, fil, ladda_ner_igen = FALSE, kontrollera_uppdatering = TRUE,
                          reserv_url = NULL, validera_xlsx = FALSE) {
  mapp <- dirname(fil)
  dir.create(mapp, showWarnings = FALSE, recursive = TRUE)
  filnamn <- basename(fil)
  finns <- file.exists(fil) && (!validera_xlsx || intern_soi_ar_xlsx(fil))

  if (finns && !ladda_ner_igen) {
    lagrad <- dplyr::filter(soi_las_filinfo(mapp), filnamn == .env$filnamn)
    if (nrow(lagrad) == 0) return(fil)                           # lagd dit för hand
    if (identical(lagrad$kalla[1], "wayback")) return(fil)       # oföränderlig kopia
    if (!kontrollera_uppdatering) return(fil)
    fjarr <- soi_fjarrinfo(url)
    if (is.null(fjarr)) return(fil)                              # inget nät, eller filen finns inte kvar
    if (soi_samma_fil(lagrad[1, ], fjarr)) return(fil)
  }

  forsok <- function(u) {
    tmp <- tempfile(fileext = ".xlsx")
    on.exit(unlink(tmp), add = TRUE)
    rubriker <- soi_ladda_ner_till(u, tmp)
    if (is.null(rubriker) || (validera_xlsx && !intern_soi_ar_xlsx(tmp))) return(NULL)
    if (!file.copy(tmp, fil, overwrite = TRUE)) return(NULL)
    rubriker
  }

  kalla <- "original"
  rubriker <- forsok(url)
  if (is.null(rubriker) && !is.null(reserv_url)) {
    kalla <- "wayback"
    rubriker <- forsok(reserv_url)
  }
  if (is.null(rubriker)) {
    # Behåll en befintlig lokal kopia hellre än att tappa den
    return(if (finns) fil else NA_character_)
  }
  soi_spara_filinfo(mapp, tibble::tibble(
    filnamn = filnamn, url = if (kalla == "wayback") reserv_url else url, kalla = kalla,
    etag = rubriker$etag, last_modified = rubriker$last_modified, storlek = rubriker$storlek,
    hamtad = Sys.time()
  ))
  fil
}

# Rader där en tabell börjar ("Cellinnehåll" i kolumn 1)
#' @noRd
soi_startrader <- function(row, col, character) {
  sort(row[which(col == 1 & stringr::str_starts(character, "Cellinneh"))])
}

# Tabellnummer per cell - tabellen börjar på raden ovanför "Cellinnehåll"
#' @noRd
soi_tabell_nr <- function(row, col, character) {
  findInterval(row, soi_startrader(row, col, character) - 1)
}

# Rad relativt "Cellinnehåll"-raden (som är rad 0)
#' @noRd
soi_rel_rad <- function(row, col, character) {
  start <- soi_startrader(row, col, character)
  nr <- findInterval(row, start - 1)
  dplyr::if_else(nr == 0, NA_integer_, as.integer(row - start[pmax(nr, 1)]))
}

#' @noRd
soi_tolka <- function(celler, fargkod, signifikans_farg) {
  celler <- celler |>
    dplyr::mutate(
      tabell_nr = soi_tabell_nr(.data$row, .data$col, .data$character),
      rel_rad = soi_rel_rad(.data$row, .data$col, .data$character),
      .by = "flik"
    ) |>
    dplyr::filter(.data$tabell_nr > 0)

  # Tabellrubrik: bas + frågetext
  titlar <- celler |>
    dplyr::filter(.data$rel_rad == -1, .data$col == 1) |>
    dplyr::mutate(
      rad1 = stringr::str_split_fixed(.data$character, "\r?\n", 2)[, 1],
      rad2 = stringr::str_split_fixed(.data$character, "\r?\n", 2)[, 2],
      har_bas = stringr::str_starts(.data$rad1, "Bas:")
    ) |>
    dplyr::transmute(
      .data$flik, .data$tabell_nr,
      bas = dplyr::if_else(.data$har_bas,
                           stringr::str_squish(stringr::str_remove(.data$rad1, "^Bas:")),
                           NA_character_),
      fraga = dplyr::if_else(.data$har_bas, .data$rad2, .data$character) |>
        stringr::str_squish() |>
        dplyr::na_if("")
    )

  # Kolumnrubriker med tillhörande grupprubrik (gäller fram till nästa grupprubrik)
  grupprubriker <- celler |>
    dplyr::filter(.data$rel_rad == 0, .data$col >= 2) |>
    dplyr::select("flik", "tabell_nr", "col", grupp = "character")

  kolumner <- celler |>
    dplyr::filter(.data$rel_rad == 1, .data$col >= 2) |>
    dplyr::select("flik", "tabell_nr", "col", kolumn = "character") |>
    dplyr::left_join(grupprubriker, by = c("flik", "tabell_nr", "col")) |>
    dplyr::arrange(.data$flik, .data$tabell_nr, .data$col) |>
    dplyr::group_by(.data$flik, .data$tabell_nr) |>
    tidyr::fill("grupp") |>
    dplyr::ungroup() |>
    dplyr::mutate(
      grupp = .data$grupp |>
        stringr::str_remove(":\\s*$") |>
        stringr::str_squish() |>
        tidyr::replace_na("Totalt"),
      kolumn = stringr::str_squish(.data$kolumn)
    )

  radetiketter <- celler |>
    dplyr::filter(.data$rel_rad >= 2, .data$col == 1) |>
    dplyr::select("flik", "tabell_nr", "row", rad = "character") |>
    dplyr::mutate(rad = stringr::str_squish(.data$rad))

  varden <- celler |>
    dplyr::filter(.data$rel_rad >= 2, .data$col >= 2, .data$data_type == "numeric") |>
    dplyr::select("flik", "tabell_nr", "row", "col", varde = "numeric", "local_format_id") |>
    dplyr::left_join(radetiketter, by = c("flik", "tabell_nr", "row")) |>
    dplyr::left_join(kolumner, by = c("flik", "tabell_nr", "col"))

  # Basstorlekar som egna kolumner i stället för egna rader
  basstorlek <- varden |>
    dplyr::filter(stringr::str_starts(.data$rad, "Antal")) |>
    dplyr::mutate(typ = dplyr::if_else(stringr::str_detect(.data$rad, "oviktade"),
                                       "n_oviktat", "n_viktat")) |>
    dplyr::select("flik", "tabell_nr", "col", "typ", "varde") |>
    tidyr::pivot_wider(names_from = "typ", values_from = "varde")

  varden |>
    dplyr::filter(!stringr::str_starts(.data$rad, "Antal")) |>
    dplyr::left_join(basstorlek, by = c("flik", "tabell_nr", "col")) |>
    dplyr::left_join(titlar, by = c("flik", "tabell_nr")) |>
    dplyr::mutate(
      matt = dplyr::if_else(stringr::str_starts(.data$rad, "Genomsnitt"), "medelvarde", "andel"),
      signifikans = signifikans_farg[fargkod[.data$local_format_id]] |>
        unname() |>
        tidyr::replace_na("ej_signifikant")
    ) |>
    # Kolumner där allt är 0 redovisas inte (för liten bas enligt tabellbeskrivningen)
    dplyr::mutate(
      ej_redovisad = all(.data$varde == 0),
      signifikans = dplyr::if_else(.data$ej_redovisad, NA_character_, .data$signifikans),
      .by = c("flik", "tabell_nr", "col")
    ) |>
    # Kön som egen variabel i stället för inbakat i grupp/kolumn
    dplyr::mutate(
      kon = dplyr::case_when(
        stringr::str_detect(.data$grupp, " - (MÄN|POJKAR)$") ~ "Man",
        stringr::str_detect(.data$grupp, " - (KVINNOR|FLICKOR)$") ~ "Kvinna",
        .data$grupp == "KÖN" ~ .data$kolumn,
        stringr::str_detect(.data$kolumn, "^(MÄN|POJKAR) ") ~ "Man",
        stringr::str_detect(.data$kolumn, "^(KVINNOR|FLICKOR) ") ~ "Kvinna",
        .default = "Totalt"
      ),
      grupp = .data$grupp |>
        stringr::str_remove(" - (MÄN|KVINNOR|POJKAR|FLICKOR)$") |>
        stringr::str_replace("^KÖN$", "Totalt"),
      kolumn = dplyr::case_when(
        .data$grupp == "Totalt" ~ "Totalt",
        .data$grupp == "VUXNA" ~ "Vuxna 20+ år",
        .data$grupp == "BARN OCH UNGDOMAR" ~ "Barn 8-19 år",
        .default = .data$kolumn
      )
    ) |>
    dplyr::arrange(.data$flik, .data$tabell_nr, .data$row, .data$col) |>
    dplyr::select("flik", "tabell_nr", "bas", "fraga", "rad", "kon", "grupp", "kolumn",
                  "varde", "matt", "signifikans", "ej_redovisad", "n_viktat", "n_oviktat",
                  rad_nr = "row", kol_nr = "col") |>
    # Nettorader är summeringar av andra svarsalternativ - exkludera dem vid summering
    dplyr::mutate(netto = stringr::str_starts(.data$rad, "Netto"), .after = "rad")
}
