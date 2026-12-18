# SCB:s Befolkningens it-användning (BITA, LE0108) via pxweb2r. Varje tabell har en egen kategorivariabel
# (AnvOmrade, TidPeriod, TypProblem, Anledning ...) som döps om till "kategori".

#' Hämta Befolkningens it-användning (SCB, BITA)
#'
#' Hämtar tabeller ur SCB:s undersökning *Befolkningens it-användning* (BITA, ämnesområdet
#' Levnadsförhållanden, LE0108) och slår ihop dem till en gemensam lång tibble. Tabellerna gäller bl.a.
#' internetanvändning, e-handel, e-legitimation och hantering av personuppgifter, för personer 16-85 år
#' (varierar något mellan år och tabeller).
#'
#' **Källa:** Statistiska centralbyrån (SCB), *Befolkningens it-användning*, statistikdatabasen
#' (PxWeb API v2), via [pxweb2r](https://github.com/FaluPeppe/pxweb2r). Standardtabellerna är:
#' \itemize{
#'   \item `TAB4853`: användning av internet efter användningsområde (bl.a. internetbank), 2021-
#'   \item `TAB4906`: köpt/beställt varor och tjänster via internet efter tidsperiod, 2021-
#'   \item `TAB4958`: problem som uppstått vid köp via internet (bl.a. bedrägeri), 2021-2025
#'   \item `TAB5097`: användning av elektronisk legitimation (eID), 2023 och 2025
#'   \item `TAB5098`: anledning till att inte använda eID, 2023 och 2025
#'   \item `TAB4891`: anledning till att inte ha lämnat uppgifter digitalt till myndigheter, 2021-
#'   \item `TAB5154`: hanterat och skyddat personuppgifter på internet, 2021-
#'   \item `TAB4760`: tillgång till internet i hemmet, 2021-
#'   \item `TAB4850`: senaste användning av internet, 2021-
#'   \item `TAB6644`: anledning till att inte använda internet de senaste tre månaderna, 2025-
#' }
#' Urvalsundersökning: värdena är skattningar med felmarginaler (`antal_fm`, `andel_fm`). Redovisningsgrupp
#' är *en* dimension, så ålder kan inte korsas med t.ex. hushållstyp eller inkomstkvintil i tabellerna.
#' Citera SCB som källa.
#'
#' @param tabeller Tabellerna som ska hämtas, som en namngiven teckenvektor med tabell-id från SCB
#'   (`c(namn = "TAB4853")`). Namnet hamnar i kolumnen `tabell`. Standard är de tio ovan.
#' @param grupp_monster Reguljärt uttryck (mot redovisningsgruppens etikett, skiftlägesokänsligt) som väljer
#'   vilka redovisningsgrupper som hämtas. Standard `"år$|samtliga|totalt"` ger åldersgrupperna och totalen;
#'   t.ex. `"år$|samtliga|totalt|kvintil|hushåll"` tar med inkomstkvintiler och hushållstyper.
#' @param visa_meddelanden `TRUE` skriver ut vilka redovisningsgrupper som hämtas. Standard `FALSE` (tyst).
#'
#' @return En tibble med `tabell` (namn), `tabell_id`, `kategori` (tabellens kategorivariabel, t.ex.
#'   användningsområde), `kon`, `grupp` (redovisningsgrupp), `grupptyp` (`"alder"` eller `"ovrig"`), `ar`,
#'   `antal`, `antal_fm` (felmarginal), `andel` (procent) och `andel_fm`. Alla tabeller har inte alla mått.
#' @examples
#' \dontrun{
#' bita <- hamta_bita_scb()
#' hamta_bita_scb(tabeller = c(internetanvandning = "TAB4853"))
#' hamta_bita_scb(grupp_monster = "år$|samtliga|totalt|kvintil|hushåll")
#' }
#' @export
hamta_bita_scb <- function(
    tabeller = c(
      internetanvandning = "TAB4853",
      ehandel            = "TAB4906",
      ehandel_problem    = "TAB4958",
      eid                = "TAB5097",
      eid_skal           = "TAB5098",
      blanketter_skal    = "TAB4891",
      personuppgifter    = "TAB5154",
      tillgang           = "TAB4760",
      senast_anvant      = "TAB4850",
      ej_internet_skal   = "TAB6644"
    ),
    grupp_monster = "år$|samtliga|totalt",
    visa_meddelanden = FALSE
) {
  if (is.null(names(tabeller)) || any(names(tabeller) == "")) {
    names(tabeller) <- dplyr::coalesce(dplyr::na_if(names(tabeller), ""), tabeller)
  }

  tabeller |>
    purrr::imap(\(tabell_id, tabell_namn) {
      bita_hamta_en_tabell(tabell_id, tabell_namn, grupp_monster, tyst = !visa_meddelanden)
    }) |>
    purrr::list_rbind()
}

# ---- Hjälpfunktioner ----

#' @noRd
bita_rensa_namn <- function(x) {
  x |>
    tolower() |>
    stringr::str_replace_all(c("å" = "a", "ä" = "a", "ö" = "o")) |>
    stringr::str_replace_all("[^a-z0-9]+", "_") |>
    stringr::str_remove_all("^_+|_+$")
}

#' @noRd
bita_hamta_en_tabell <- function(tabell_id, tabell_namn, grupp_monster, tyst = FALSE) {
  meta <- pxweb2r::pxweb2_get_metadata(tabell_id)

  varden <- pxweb2r::pxweb2_get_values(meta, include_aggregations = "none", quiet = TRUE)

  valda_grupper <- varden$Redovisningsgrupp |>
    dplyr::filter(stringr::str_detect(tolower(.data$label), grupp_monster))

  if (nrow(valda_grupper) == 0) {
    stop(tabell_id, ": inga redovisningsgrupper matchar grupp_monster = \"", grupp_monster, "\"", call. = FALSE)
  }

  if (!tyst) {
    message(tabell_namn, " (", tabell_id, "): ", paste(valda_grupper$label, collapse = ", "))
  }

  # Alla värden för alla variabler, utom Redovisningsgrupp som begränsas
  fraga <- purrr::map(varden, \(x) "*")
  fraga$Redovisningsgrupp <- valda_grupper$code

  pxweb2r::pxweb2_get_data(
    table = meta,
    query = fraga,
    include_aggregations = "none",
    quiet = TRUE
  ) |>
    dplyr::rename_with(bita_rensa_namn) |>
    bita_harmonisera(tabell_id = tabell_id, tabell_namn = tabell_namn)
}

#' @noRd
bita_harmonisera <- function(df, tabell_id, tabell_namn) {
  kanda_kolumner <- c("kon", "redovisningsgrupp", "tabellinnehall", "ar", "value")

  # Kategorivariabeln = den kolumn som inte är känd (och inte en kodkolumn)
  kategori_kol <- setdiff(names(df), kanda_kolumner) |>
    stringr::str_subset("_kod$", negate = TRUE)

  if (length(kategori_kol) != 1) {
    stop(tabell_id, ": hittade inte exakt en kategorikolumn, utan: ",
         paste(kategori_kol, collapse = ", "), call. = FALSE)
  }

  df |>
    dplyr::rename(
      kategori = dplyr::all_of(kategori_kol),
      grupp = "redovisningsgrupp",
      matt = "tabellinnehall",
      varde = "value"
    ) |>
    dplyr::select(-dplyr::ends_with("_kod")) |>
    dplyr::mutate(
      tabell = tabell_namn,
      tabell_id = tabell_id,
      kategori = stringr::str_squish(.data$kategori),
      ar = as.integer(.data$ar),
      grupptyp = dplyr::if_else(stringr::str_detect(.data$grupp, "år$"), "alder", "ovrig"),
      matt = dplyr::case_when(
        stringr::str_detect(.data$matt, "^Antal.*felmarginal") ~ "antal_fm",
        stringr::str_detect(.data$matt, "^Antal")              ~ "antal",
        stringr::str_detect(.data$matt, "^Andel.*felmarginal") ~ "andel_fm",
        stringr::str_detect(.data$matt, "^Andel")              ~ "andel",
        .default = bita_rensa_namn(.data$matt)
      )
    ) |>
    tidyr::pivot_wider(names_from = "matt", values_from = "varde") |>
    dplyr::relocate("tabell", "tabell_id", "kategori", "kon", "grupp", "grupptyp", "ar")
}
