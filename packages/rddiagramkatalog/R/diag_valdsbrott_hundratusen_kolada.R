#' Diagram: våldsbrott per 100 000 invånare (Kolada)
#'
#' Stapeldiagram över anmälda våldsbrott per 100 000 invånare i valt läns
#' kommuner senaste år, ett diagram per valt nyckeltal (brottstyp). Standard
#' är N07549 (misshandel mot kvinna, inomhus, bekant med offret), N07537 och
#' N07403 (summa våldsbrott). Fler brottstyper kan väljas genom att lägga
#' till nyckeltal från Kolada. För N07549 och N07403 läggs en förklaring av
#' brottstypen till under diagrammet. Data laddas automatiskt ned från Kolada
#' (RKA), källa BRÅ och SCB.
#'
#' @param utmapp Mapp där figuren sparas. Måste finnas om
#'   `skriv_diagramfil = TRUE`.
#' @param region_vekt Vilket län (länskod, två siffror) vars kommuner ska
#'   jämföras. Ett län åt gången.
#' @param skriv_diagramfil Skall figurerna sparas.
#' @param returnera_data Skall data läggas i R-studios globala miljö.
#' @param returnera_figur Skall en lista med figurer returneras.
#' @param diag_fargvekt Vilka färger som ska användas i diagrammen.
#' @param kpi Vilka nyckeltal (brottstyper) från Kolada som ska visas, t.ex.
#'   "N07403" för våldsbrott. Ett diagram skapas per nyckeltal.
#' @param tid Vilka år som ska hämtas. Ett högt slutår ger alltid senaste
#'   tillgängliga år.
#' @param ggobjektfilnamn_utan_tid Om `TRUE` tas årtalen bort ur namnen på
#'   ggplot-objekten i den returnerade listan (för t.ex. R-markdownrapporter).
#' @param data_namm Namn på dataobjektet som läggs i globala miljön om
#'   `returnera_data = TRUE`.
#'
#' @return En namngiven lista med `ggplot`-objekt.
#' @export
diag_valdsbrott_hundratusen_kolada <- function(utmapp = rdverktyg::utskriftsmapp(),
                                               region_vekt = "20",
                                               skriv_diagramfil = TRUE,
                                               returnera_data = FALSE,
                                               returnera_figur = TRUE,
                                               diag_fargvekt = rddiagram::diagramfarger("rus_sex"),
                                               kpi = c("N07549", "N07537", "N07403"),
                                               tid = 2000:2100,
                                               ggobjektfilnamn_utan_tid = TRUE,
                                               data_namm = "valdsbrott_hundratusen_df") {

  utmapp <- intern_sakerstall_utmapp(utmapp, skriv_diagramfil)
  gg_list <- list()

  if (length(region_vekt) != 1 || nchar(region_vekt) != 2) {
    stop("`region_vekt` ska vara en länskod (två siffror), ett län åt gången.", call. = FALSE)
  }

  vald_region <- rdverktyg::skapa_kortnamn_lan(rdverktyg::hamtaregion_kod_namn(region_vekt)$region)

  valdsbrott_hundratusen_df <- rdverktyg::hamta_kolada_df(
    kpi = kpi,
    rdverktyg::hamtakommuner(region_vekt, tamedlan = FALSE, tamedriket = FALSE),
    valda_ar = tid) |>
    dplyr::select(ar, region, variabelkod, variabel, varde) |>
    dplyr::mutate(region = rdverktyg::skapa_kortnamn_lan(region, byt_ut_riket_mot_sverige = TRUE))

  if (returnera_data == TRUE) {
    assign(data_namm, valdsbrott_hundratusen_df, envir = .GlobalEnv)
  }

  diagram_capt <- "Källa: BRÅ och SCB (via Kolada)\nBearbetning: Samhällsanalys, Region Dalarna"
  
  # Förklaring av brottstypen under diagrammet, för nyckeltal där det behövs
  capt_tillagg <- c(
    N07549 = "Avser antal anmälda misshandelsbrott (inkl. grov) mot kvinna 18 år eller äldre, inomhus, bekant med offret.",
    N07403 = paste0("Avser summering av: Försök till mord eller dråp, misshandel inkl. grov, våldtäkt inkl. grov, grov kvinnofridskränkning,\n",
                    "grov fridskränkning, våld mot tjänsteman och rån inkl. grovt."))

  # Senaste år per nyckeltal; nyckeltal utan data hoppas över med en varning
  brott_senaste_df <- valdsbrott_hundratusen_df |>
    dplyr::filter(!is.na(varde)) |>
    dplyr::group_by(variabelkod) |>
    dplyr::filter(ar == max(ar)) |>
    dplyr::ungroup()

  saknas_kpi <- setdiff(kpi, unique(brott_senaste_df$variabelkod))
  if (length(saknas_kpi) > 0) {
    warning("Ingen data från Kolada för nyckeltal ", paste(saknas_kpi, collapse = ", "),
            " för valda år (tid) - inget diagram skapas för dessa.", call. = FALSE)
  }

  valda_kpi <- intersect(kpi, unique(brott_senaste_df$variabelkod))

  if (length(valda_kpi) > 0) {

    # Brottstypens namn: text före första kommatecknet i Kolada-namnet
    brott_namn <- purrr::map_chr(valda_kpi, \(valt_kpi) {
      brott_senaste_df |>
        dplyr::filter(variabelkod == valt_kpi) |>
        dplyr::pull(variabel) |>
        unique() |>
        dplyr::first() |>
        stringr::str_remove(",.*")
    })

    senaste_ar <- purrr::map_chr(valda_kpi, \(valt_kpi) {
      as.character(max(brott_senaste_df$ar[brott_senaste_df$variabelkod == valt_kpi]))
    })

    # Filnamn: ASCII, gemener, allt utom bokstäver och siffror ersätts med "_"
    variabel_fil <- brott_namn |>
      stringi::stri_trans_general("Latin-ASCII") |>
      tolower() |>
      stringr::str_replace_all("[^a-z0-9]+", "_") |>
      stringr::str_remove_all("^_|_$")

    diagramfilnamn <- paste0(variabel_fil, "_", vald_region, "_ar_", senaste_ar, ".png")

    gg_list <- purrr::pmap(
      list(valda_kpi, brott_namn, senaste_ar, diagramfilnamn),
      \(valt_kpi, valt_brott_namn, valt_ar, filnamn) {
        rddiagram::SkapaStapelDiagram(
          skickad_df = brott_senaste_df |>
            dplyr::filter(variabelkod == valt_kpi),
          skickad_x_var = "region",
          skickad_y_var = "varde",
          manual_x_axis_text_vjust = 1,
          manual_x_axis_text_hjust = 1,
          x_axis_sort_value = TRUE,
          diagram_titel = paste0(valt_brott_namn, " i ", vald_region, " år ", valt_ar),
          output_mapp = utmapp,
          filnamn_diagram = filnamn,
          diagram_capt = if (valt_kpi %in% names(capt_tillagg)) {
            paste0(diagram_capt, "\n", capt_tillagg[[valt_kpi]])
          } else {
            diagram_capt
          },
          stodlinjer_avrunda_fem = TRUE,
          x_axis_lutning = 45,
          manual_y_axis_title = "Antal/100 000 inv",
          manual_color = diag_fargvekt,
          skriv_till_diagramfil = skriv_diagramfil)
      }) |>
      purrr::set_names(diagramfilnamn |> stringr::str_remove(".png"))

    # Ta bort tidsbestämningen (t.ex. "_ar_2024") ur objektnamnen, för t.ex. R-markdownrapporter
    if (ggobjektfilnamn_utan_tid == TRUE) {
      names(gg_list) <- stringr::str_remove(names(gg_list), "_ar_\\d{4}(_\\d{4})?$")
    }
  }

  if (returnera_figur == TRUE) return(gg_list)
}
