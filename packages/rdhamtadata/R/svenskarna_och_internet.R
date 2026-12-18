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
#'   Eleverna gavs ut det året) - ange `rapport = "alla"` för att få med det året.
#' @param rapport Bara relevant när `ar` anges. `"karna"` (standard) ger bara den årliga
#'   huvudundersökningen *Svenskarna och internet*, utan Barnen/Eleverna/Pensionärerna/Skolbarnen
#'   (egna undersökningar för andra åldersgrupper), valspecialer och engångsstudier (AI, källkritik,
#'   digitalt utanförskap, sociala medier efter döden). `"alla"` tar med allt.
#' @param url Adress till tabellbilagan (Excel). Standard är 2026 års utgåva. Ignoreras om `ar` anges.
#' @param fil Sökväg till en redan nedladdad tabellbilaga. Då används inte `url`. Ignoreras om `ar` anges.
#' @param mapp Mapp där filen (eller, med `ar` angivet, filerna) sparas vid nedladdning. Standard är
#'   en temporär mapp.
#' @param ladda_ner_igen `TRUE` laddar ner även om filen redan finns i `mapp`.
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
    mapp = tempdir(),
    ladda_ner_igen = FALSE,
    hoppa_over_flikar = "Tabellbeskrivning",
    signifikans_farg = c("FFB1CF72" = "hogre", "FFF06B50" = "lagre")
) {
  rapport <- match.arg(rapport)

  if (!is.null(ar)) {
    return(intern_soi_las_flera_ar(intern_soi_tolka_ar(ar, rapport), rapport, mapp, ladda_ner_igen))
  }

  if (is.null(fil)) {
    fil <- file.path(mapp, basename(url))
    soi_ladda_ner(url, fil, ladda_ner_igen)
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

#' @noRd
soi_ladda_ner <- function(url, fil, ladda_ner_igen = FALSE) {
  if (file.exists(fil) && !ladda_ner_igen) return(invisible(fil))

  tryCatch(
    httr2::request(url) |> httr2::req_timeout(300) |> httr2::req_perform(path = fil),
    error = function(e) {
      if (file.exists(fil)) file.remove(fil)
      stop("Nedladdningen misslyckades (", url, "): ", conditionMessage(e), call. = FALSE)
    }
  )
  invisible(fil)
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
