#' Diagram: förtroende för rättsväsendet (Kolada)
#'
#' Två stapeldiagram över andelen med mycket stort eller ganska stort
#' förtroende för rättsväsendet, uppdelat på kön: ett över tid för valt län
#' och ett som jämför samtliga län senaste år. Data laddas automatiskt ned
#' från Kolada (RKA), källa BRÅ:s nationella trygghetsundersökning (NTU),
#' nyckeltal N07600.
#'
#' @param utmapp Mapp där figuren sparas. Måste finnas om
#'   `skriv_diagramfil = TRUE`.
#' @param region_vekt Vilket län (länskod, två siffror) som ska väljas. Ett
#'   län åt gången.
#' @param skriv_diagramfil Skall figurerna sparas.
#' @param returnera_data Skall data läggas i R-studios globala miljö.
#' @param returnera_figur Skall en lista med figurer returneras.
#' @param diag_fargvekt Vilka färger som ska användas i diagrammen (en per
#'   kön).
#' @param tid Vilka år som ska hämtas. Ett högt slutår ger alltid senaste
#'   tillgängliga år.
#' @param ggobjektfilnamn_utan_tid Om `TRUE` tas årtalen bort ur namnen på
#'   ggplot-objekten i den returnerade listan (för t.ex. R-markdownrapporter).
#' @param data_namm Namn på dataobjektet som läggs i globala miljön om
#'   `returnera_data = TRUE`.
#'
#' @return En namngiven lista med `ggplot`-objekt.
#' @export
diag_fortroende_rattsvasende_kolada <- function(utmapp = rdverktyg::utskriftsmapp(),
                                                region_vekt = "20",
                                                skriv_diagramfil = TRUE,
                                                returnera_data = FALSE,
                                                returnera_figur = TRUE,
                                                diag_fargvekt = rddiagram::diagramfarger("kon"),
                                                tid = 2000:2100,
                                                ggobjektfilnamn_utan_tid = TRUE,
                                                data_namm = "fortroende_df") {

  utmapp <- intern_sakerstall_utmapp(utmapp, skriv_diagramfil)
  gg_list <- list()

  if (length(region_vekt) != 1 || nchar(region_vekt) != 2) {
    stop("`region_vekt` ska vara en länskod (två siffror), ett län åt gången.", call. = FALSE)
  }

  vald_region <- rdverktyg::skapa_kortnamn_lan(rdverktyg::hamtaregion_kod_namn(region_vekt)$region)

  fortroende_df <- rdverktyg::hamta_kolada_df(kpi = "N07600", rdverktyg::hamtaAllaLan(), valda_ar = tid) |>
    dplyr::mutate(region = rdverktyg::skapa_kortnamn_lan(region))

  if (returnera_data == TRUE) {
    assign(data_namm, fortroende_df, envir = .GlobalEnv)
  }

  diagram_capt <- paste0("Källa: BRÅ:s nationella trygghetsundersökning (via Kolada)\n",
                         "Bearbetning: Samhällsanalys, Region Dalarna\n",
                         "Diagramförklaring: Andel som har svarat Mycket stort eller Ganska stort på frågan\n",
                         "Om du tänker dig rättsväsendet som en helhet. Hur stort eller litet förtroende har du för rättsväsendet?")

  # Valt län över tid
  tid_df <- fortroende_df |>
    dplyr::filter(region == vald_region,
                  !is.na(varde)) |>
    dplyr::mutate(ar = as.character(ar))

  if (nrow(tid_df) == 0) {
    stop("Ingen data från Kolada för ", vald_region, " (region_vekt = \"", region_vekt, "\") och valda år (tid).",
         call. = FALSE)
  }

  diagramfilnamn <- paste0("fortroende_rattsvasande_", vald_region, "_ar_", min(tid_df$ar), "_", max(tid_df$ar), ".png")

  gg_obj <- rddiagram::SkapaStapelDiagram(
    skickad_df = tid_df,
    skickad_x_var = "ar",
    skickad_y_var = "varde",
    skickad_x_grupp = "kon",
    procent_0_100_10intervaller = TRUE,
    diagram_titel = paste0("Andel med mycket stort eller ganska stort förtroende för rättsväsendet i ", vald_region),
    output_mapp = utmapp,
    filnamn_diagram = diagramfilnamn,
    diagram_capt = diagram_capt,
    x_axis_lutning = 0,
    manual_y_axis_title = "procent",
    manual_color = diag_fargvekt,
    skriv_till_diagramfil = skriv_diagramfil)

  gg_list <- c(gg_list, list(gg_obj))
  names(gg_list)[[length(gg_list)]] <- diagramfilnamn |> stringr::str_remove(".png")

  # Samtliga län senaste år
  jmf_df <- fortroende_df |>
    dplyr::filter(!is.na(varde)) |>
    dplyr::filter(ar == max(ar))

  senaste_ar <- max(jmf_df$ar)
  diagramfilnamn <- paste0("fortroende_rattsvasande_sverige_ar_", senaste_ar, ".png")

  gg_obj <- rddiagram::SkapaStapelDiagram(
    skickad_df = jmf_df,
    skickad_x_var = "region",
    skickad_y_var = "varde",
    skickad_x_grupp = "kon",
    procent_0_100_10intervaller = TRUE,
    diagram_titel = paste0("Andel med mycket stort eller ganska stort förtroende för rättsväsendet i Sverige år ", senaste_ar),
    manual_x_axis_text_vjust = 1,
    manual_x_axis_text_hjust = 1,
    output_mapp = utmapp,
    filnamn_diagram = diagramfilnamn,
    x_axis_sort_value = TRUE,
    x_axis_sort_grp = 1,
    vand_sortering = TRUE,
    diagram_capt = diagram_capt,
    stodlinjer_avrunda_fem = TRUE,
    x_axis_lutning = 45,
    manual_y_axis_title = "procent",
    manual_color = diag_fargvekt,
    skriv_till_diagramfil = skriv_diagramfil)

  gg_list <- c(gg_list, list(gg_obj))
  names(gg_list)[[length(gg_list)]] <- diagramfilnamn |> stringr::str_remove(".png")

  # Ta bort tidsbestämningen (t.ex. "_ar_2017_2024" eller "_ar_2024") ur objektnamnen, för t.ex. R-markdownrapporter
  if (ggobjektfilnamn_utan_tid == TRUE) {
    names(gg_list) <- stringr::str_remove(names(gg_list), "_ar_\\d{4}(_\\d{4})?$")
  }

  if (returnera_figur == TRUE) return(gg_list)
}
