#' Diagram: tillgång till service och vård (Kolada)
#'
#' Två stapeldiagram för vald region: tillgång till service (andel invånare
#' med dagligvarubutik respektive grundskola inom 2 km) första och senaste
#' år, samt tillgång till vård (andel som instämmer i att de har tillgång
#' till den hälso- och sjukvård de behöver) över tid per kön. Data laddas
#' automatiskt ned från Kolada (RKA), källor Tillväxtverket/Pipos respektive
#' Hälso- och sjukvårdsbarometern.
#'
#' @param utmapp Mapp där figuren sparas. Måste finnas om
#'   `skriv_diagramfil = TRUE`.
#' @param region_vekt Vilken region (regionkod) som ska väljas. En region åt
#'   gången.
#' @param skriv_diagramfil Skall figurerna sparas.
#' @param diag_service Skapa diagram: tillgång till dagligvarubutik och
#'   grundskola, första och senaste år.
#' @param diag_vard Skapa diagram: tillgång till hälso- och sjukvård över tid
#'   per kön.
#' @param returnera_data Skall data läggas i R-studios globala miljö.
#' @param returnera_figur Skall en lista med figurer returneras.
#' @param diag_fargvekt Vilka färger som ska användas i servicediagrammet.
#' @param diag_fargvekt_kon Vilka färger som ska användas i vårddiagrammet
#'   (en per kön).
#' @param tid_service Vilka år som ska hämtas för servicediagrammet. Ett högt
#'   slutår ger alltid senaste tillgängliga år.
#' @param tid_vard Vilka år som ska hämtas för vårddiagrammet. Ett högt
#'   slutår ger alltid senaste tillgängliga år.
#' @param ggobjektfilnamn_utan_tid Om `TRUE` tas årtalen bort ur namnen på
#'   ggplot-objekten i den returnerade listan (för t.ex. R-markdownrapporter).
#' @param data_namm_service Namn på dataobjektet för service som läggs i
#'   globala miljön om `returnera_data = TRUE`.
#' @param data_namm_vard Namn på dataobjektet för vård som läggs i globala
#'   miljön om `returnera_data = TRUE`.
#'
#' @return En namngiven lista med `ggplot`-objekt.
#' @export
diag_service_vard_kolada <- function(utmapp = rdverktyg::utskriftsmapp(),
                                     region_vekt = "20",
                                     skriv_diagramfil = TRUE,
                                     diag_service = TRUE,
                                     diag_vard = TRUE,
                                     returnera_data = FALSE,
                                     returnera_figur = TRUE,
                                     diag_fargvekt = rddiagram::diagramfarger("rus_sex"),
                                     diag_fargvekt_kon = rddiagram::diagramfarger("kon"),
                                     tid_service = 2012:2100,
                                     tid_vard = 2016:2100,
                                     ggobjektfilnamn_utan_tid = TRUE,
                                     data_namm_service = "service",
                                     data_namm_vard = "vard") {

  utmapp <- intern_sakerstall_utmapp(utmapp, skriv_diagramfil)
  gg_list <- list()

  if (length(region_vekt) != 1) stop("`region_vekt` får bara innehålla en region.", call. = FALSE)

  vald_region <- rdverktyg::skapa_kortnamn_lan(rdverktyg::hamtaregion_kod_namn(region_vekt)$region)

  # Tillgång till service: dagligvarubutik och grundskola inom 2 km
  if (diag_service == TRUE) {

    service_df <- rdverktyg::hamta_kolada_df(kpi = c("N07530", "N07531"), region_vekt, valda_ar = tid_service) |>
      dplyr::filter(!is.na(varde)) |>
      dplyr::select(-dplyr::any_of("kon")) |>
      dplyr::mutate(variabel = dplyr::case_when(
        stringr::str_detect(variabel, stringr::regex("dagligvarubutik", ignore_case = TRUE)) ~ "Dagligvarubutik inom 2km",
        stringr::str_detect(variabel, stringr::regex("grundskola", ignore_case = TRUE)) ~ "Grundskola inom 2km",
        TRUE ~ variabel))

    if (nrow(service_df) == 0) {
      stop("Ingen servicedata från Kolada för ", vald_region, " för valda år (tid_service).", call. = FALSE)
    }

    if (returnera_data == TRUE) {
      assign(data_namm_service, service_df, envir = .GlobalEnv)
    }

    # Första och senaste år
    service_diagram_df <- service_df |>
      dplyr::filter(ar %in% c(min(ar), max(ar))) |>
      dplyr::mutate(ar = as.character(ar))

    diagramfilnamn <- paste0("service_", vald_region, "_ar_", min(service_diagram_df$ar), "_", max(service_diagram_df$ar), ".png")
    diagram_capt <- paste0("Källa: Tillväxtverket/Pipos (via Kolada)\n",
                           "Bearbetning: Samhällsanalys, Region Dalarna\n",
                           "Diagramförklaring: Invånare med tillgång till dagligvarubutik inom 2 km, andel (%).\n",
                           "Invånare 0-16 år med tillgång till grundskola inom 2 km, andel (%).")

    gg_obj <- rddiagram::SkapaStapelDiagram(
      skickad_df = service_diagram_df,
      skickad_x_var = "ar",
      skickad_y_var = "varde",
      skickad_x_grupp = "variabel",
      diagram_titel = paste0("Tillgång till service och tjänster i ", vald_region),
      output_mapp = utmapp,
      filnamn_diagram = diagramfilnamn,
      diagram_capt = diagram_capt,
      stodlinjer_avrunda_fem = TRUE,
      procent_0_100_10intervaller = TRUE,
      x_axis_lutning = 0,
      manual_y_axis_title = "procent",
      manual_color = diag_fargvekt,
      skriv_till_diagramfil = skriv_diagramfil)

    gg_list <- c(gg_list, list(gg_obj))
    names(gg_list)[[length(gg_list)]] <- diagramfilnamn |> stringr::str_remove(".png")
  }

  # Tillgång till vård över tid, per kön
  if (diag_vard == TRUE) {

    vard_df <- rdverktyg::hamta_kolada_df(kpi = "U70449", region_vekt, valda_ar = tid_vard)

    if (returnera_data == TRUE) {
      assign(data_namm_vard, vard_df, envir = .GlobalEnv)
    }

    vard_diagram_df <- vard_df |>
      dplyr::filter(!is.na(varde)) |>
      dplyr::mutate(ar = as.character(ar))

    if (nrow(vard_diagram_df) == 0) {
      stop("Ingen vårddata från Kolada för ", vald_region, " för valda år (tid_vard).", call. = FALSE)
    }

    diagramfilnamn <- paste0("vard_", vald_region, "_ar_", min(vard_diagram_df$ar), "_", max(vard_diagram_df$ar), ".png")
    diagram_capt <- paste0("Källa: Hälso- och sjukvårdsbarometern (via Kolada), bearbetning av Samhällsanalys, Region Dalarna\n",
                           "Diagramförklaring: Andel invånare som har svarat att de instämmer helt eller delvis\n",
                           "i påståendet om att de har tillgång till den hälso- och sjukvård som de behöver.")

    gg_obj <- rddiagram::SkapaStapelDiagram(
      skickad_df = vard_diagram_df,
      skickad_x_var = "ar",
      skickad_y_var = "varde",
      skickad_x_grupp = "kon",
      diagram_titel = paste0("Tillgång till vård i ", vald_region),
      output_mapp = utmapp,
      filnamn_diagram = diagramfilnamn,
      diagram_capt = diagram_capt,
      stodlinjer_avrunda_fem = TRUE,
      procent_0_100_10intervaller = TRUE,
      x_axis_lutning = 0,
      manual_y_axis_title = "procent",
      manual_color = diag_fargvekt_kon,
      skriv_till_diagramfil = skriv_diagramfil)

    gg_list <- c(gg_list, list(gg_obj))
    names(gg_list)[[length(gg_list)]] <- diagramfilnamn |> stringr::str_remove(".png")
  }

  # Ta bort tidsbestämningen (t.ex. "_ar_2012_2024") ur objektnamnen, för t.ex. R-markdownrapporter
  if (ggobjektfilnamn_utan_tid == TRUE && length(gg_list) > 0) {
    names(gg_list) <- stringr::str_remove(names(gg_list), "_ar_\\d{4}(_\\d{4})?$")
  }

  if (returnera_figur == TRUE) return(gg_list)
}
