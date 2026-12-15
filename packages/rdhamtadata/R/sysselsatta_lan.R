# Sysselsatta per län och år (dagbefolkning, dvs. efter arbetsställets belägenhet) från SCB, som nämnare
# till t.ex. "varsel per 1 000 sysselsatta". Tre tabeller kedjas ihop:
#   AM0207/AM0207K/DagSNI07KonK  (RAMS, 16+ år)   2008-2018  -> TAB900
#   AM0207/AM0207Z/DagSni07KonKN (RAMS, 16+ år)   2019       -> TAB5837 (2020-2021 finns också i BAS)
#   AM0210/AM0210B/ArbStDoNArNN  (BAS, 15-74 år)  2020-      -> TAB3785
# BAS och RAMS har olika åldersavgränsning och metod, så serien har ett litet nivåskifte vid 2019/2020
# (för Dalarna 2020: RAMS 132 986, BAS 135 522, drygt 1,9 procent). Samma kedjning används i
# diag_forandr_branscher_bubblor_scb() i rddiagramkatalog.

sysselsatta_lan_cache <- new.env(parent = emptyenv())

# Länskoder (och riket, "00") som de skrivs i SCB:s tabeller
sysselsatta_lan_regionkoder <- c("00", sprintf("%02d", c(1, 3:10, 12:14, 17:25)))

#' Hämta antal sysselsatta per län och år (SCB)
#'
#' Sysselsatta efter arbetsställets belägenhet (dagbefolkning) per län och riket, årsvis från 2008, som
#' nämnare till t.ex. varsel per 1 000 sysselsatta. Serien kedjar ihop tre SCB-tabeller: RAMS
#' (16 år och äldre) till och med 2019 och BAS (15-74 år) från 2020. Åldersavgränsningen skiljer, så det
#' finns ett litet nivåskifte mellan 2019 och 2020 (för Dalarna drygt 1,9 procent för 2020). Tabellen
#' sparas under sessionen.
#'
#' @param hamta_ny `TRUE` = hoppa över sessionens cache och hämta om från SCB.
#'
#' @return En tibble med `ar` (heltal), `regionkod` (tvåsiffrig länskod, `"00"` för riket), `region`,
#'   `sysselsatta` och `kalla` (`"RAMS"` eller `"BAS"`).
#' @examples
#' \dontrun{
#' hamta_sysselsatta_lan_ar_scb()
#' }
#' @export
hamta_sysselsatta_lan_ar_scb <- function(hamta_ny = FALSE) {
  if (!hamta_ny && exists("df", envir = sysselsatta_lan_cache, inherits = FALSE)) {
    return(get("df", envir = sysselsatta_lan_cache, inherits = FALSE))
  }

  giltiga <- function(tabell) pxweb2r::pxweb2_get_values(tabell, "Tid", quiet = TRUE)$code

  # RAMS-tabellerna saknar en riktig "totalt"-kod för kön och näringsgren: hämta alla och summera
  hamta_rams <- function(tabell, ar) {
    ar <- intersect(as.character(ar), giltiga(tabell))
    if (length(ar) == 0) return(NULL)
    px <- pxweb2r::pxweb2_get_data(
      table = tabell,
      query = list(Region = sysselsatta_lan_regionkoder, SNI2007 = "*", Kon = "*", ContentsCode = "*", Tid = ar),
      quiet = TRUE
    )
    px |>
      dplyr::group_by(regionkod = .data[["region_kod"]], region = .data[["region"]], ar = .data[["år"]]) |>
      dplyr::summarise(sysselsatta = sum(.data[["value"]], na.rm = TRUE), .groups = "drop") |>
      dplyr::mutate(kalla = "RAMS")
  }

  hamta_bas <- function() {
    cont <- pxweb2r::pxweb2_get_values("TAB3785", "ContentsCode", quiet = TRUE)
    dagbef <- cont$code[!grepl("bostad", cont$label)]
    px <- pxweb2r::pxweb2_get_data(
      table = "TAB3785",
      query = list(Region = sysselsatta_lan_regionkoder, SNI2007 = "A-U+US", Kon = "totalt",
                   Fodelseregion = "totalt", ContentsCode = dagbef, Tid = "*"),
      quiet = TRUE
    )
    px |>
      dplyr::transmute(
        regionkod = .data[["region_kod"]], region = .data[["region"]], ar = .data[["år"]],
        sysselsatta = .data[["value"]], kalla = "BAS"
      )
  }

  df <- dplyr::bind_rows(
    hamta_rams("TAB900", 2008:2018),
    hamta_rams("TAB5837", 2019),
    hamta_bas()
  ) |>
    dplyr::mutate(
      ar = as.integer(.data$ar),
      regionkod = as.character(.data$regionkod),
      region = stringr::str_squish(stringr::str_remove(.data$region, "^\\d+\\s*"))
    ) |>
    dplyr::arrange(.data$regionkod, .data$ar)

  assign("df", df, envir = sysselsatta_lan_cache)
  df
}
