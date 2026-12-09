#' Diagram: insamlat kommunalt avfall (Kolada och SCB)
#'
#' Två stapeldiagram för valt län över tid: insamlat kommunalt avfall per
#' (justerad) invånare, och insamlat avfall i relation till BRP (kg per
#' miljon kronor). Avfallsdata och antal invånare laddas automatiskt ned från
#' Kolada (RKA), källa Avfall Sverige, och BRP från SCB:s öppna
#' statistikdatabas (TAB3138).
#'
#' @param utmapp Mapp där figuren sparas. Måste finnas om
#'   `skriv_diagramfil = TRUE`.
#' @param region_vekt Vilket län (länskod, två siffror) som ska väljas. Ett
#'   län åt gången (BRP finns bara på länsnivå).
#' @param skriv_diagramfil Skall figurerna sparas.
#' @param returnera_data Skall data läggas i R-studios globala miljö.
#' @param returnera_figur Skall en lista med figurer returneras.
#' @param diag_fargvekt Vilka färger som ska användas i diagrammen.
#' @param tid Vilka år som ska hämtas från Kolada. Ett högt slutår ger
#'   alltid senaste tillgängliga år.
#' @param ggobjektfilnamn_utan_tid Om `TRUE` tas årtalen bort ur namnen på
#'   ggplot-objekten i den returnerade listan (för t.ex. R-markdownrapporter).
#' @param data_namm Namn på avfallsdataobjektet som läggs i globala miljön om
#'   `returnera_data = TRUE`.
#' @param data_namm_brp Namn på dataobjektet med avfall/BRP som läggs i
#'   globala miljön om `returnera_data = TRUE`.
#'
#' @return En namngiven lista med `ggplot`-objekt.
#' @export
diag_avfall_kolada <- function(utmapp = rdverktyg::utskriftsmapp(),
                               region_vekt = "20",
                               skriv_diagramfil = TRUE,
                               returnera_data = FALSE,
                               returnera_figur = TRUE,
                               diag_fargvekt = rddiagram::diagramfarger("rus_sex"),
                               tid = 2013:2100,
                               ggobjektfilnamn_utan_tid = TRUE,
                               data_namm = "avfall_df",
                               data_namm_brp = "avfall_brp_df") {

  utmapp <- intern_sakerstall_utmapp(utmapp, skriv_diagramfil)
  gg_list <- list()

  if (length(region_vekt) != 1 || nchar(region_vekt) != 2) {
    stop("`region_vekt` ska vara en länskod (två siffror), ett län åt gången.", call. = FALSE)
  }

  # ========================================== Avfall (Kolada) ============================================
  avfall_kpi_df <- rdverktyg::hamta_kolada_df(kpi = c("U07801", "U07485", "U07483", "U07484", "U07482"),
                                              region_vekt, valda_ar = tid)
  invanare_df <- rdverktyg::hamta_kolada_df(kpi = "N01951", region_vekt, valda_ar = tid, konsuppdelat = FALSE)

  avfall_df <- dplyr::bind_rows(avfall_kpi_df, invanare_df) |>
    dplyr::mutate(
      ar = as.integer(ar),
      variabel_kort = dplyr::case_when(
        variabelkod == "U07801" ~ "Insamlat kommunalt avfall totalt, kg/invånare (justerat)",
        variabelkod == "U07485" ~ "Insamlat farligt avfall (inkl. elavfall och batterier), kg/person",
        variabelkod == "U07483" ~ "Insamlat förpackningar och returpapper, kg/person",
        variabelkod == "U07484" ~ "Insamlat grovavfall, kg/person",
        variabelkod == "U07482" ~ "Insamlat mat- och restavfall, kg/person",
        variabelkod == "N01951" ~ "Invånare totalt, antal")) |>
    dplyr::select(ar, region, variabel_kort, varde)

  if (returnera_data == TRUE) {
    assign(data_namm, avfall_df, envir = .GlobalEnv)
  }

  per_inv_df <- avfall_df |>
    dplyr::filter(variabel_kort == "Insamlat kommunalt avfall totalt, kg/invånare (justerat)",
                  !is.na(varde))

  if (nrow(per_inv_df) == 0) {
    stop("Ingen avfallsdata från Kolada för region_vekt = \"", region_vekt, "\" och valda år (tid).", call. = FALSE)
  }

  vald_region <- unique(per_inv_df$region)

  # ========================================== Avfall per invånare ============================================
  diagramfilnamn <- paste0("avfall_", vald_region, "_ar_", min(per_inv_df$ar), "_", max(per_inv_df$ar), ".png")
  diagram_capt <- paste0("Källa: Avfall Sverige (via Kolada)\n",
                         "Bearbetning: Samhällsanalys, Region Dalarna\n",
                         "Diagramförklaring: Antal kilogram kommunalt avfall per justerat invånarantal i ", vald_region)

  gg_obj <- rddiagram::SkapaStapelDiagram(
    skickad_df = per_inv_df |> dplyr::mutate(ar = as.character(ar)),
    skickad_x_var = "ar",
    skickad_y_var = "varde",
    diagram_titel = paste0("Insamlat avfall i ", vald_region),
    output_mapp = utmapp,
    filnamn_diagram = diagramfilnamn,
    diagram_capt = diagram_capt,
    stodlinjer_avrunda_fem = TRUE,
    x_axis_lutning = 0,
    manual_y_axis_title = "Kg per invånare",
    manual_color = diag_fargvekt,
    skriv_till_diagramfil = skriv_diagramfil)

  gg_list <- c(gg_list, list(gg_obj))
  names(gg_list)[[length(gg_list)]] <- diagramfilnamn |> stringr::str_remove(".png")

  # ========================================== Avfall i relation till BRP ============================================
  # BRP, löpande priser, mnkr (SCB, ENS2010)
  brp_df <- pxweb2r::pxweb2_get_data(
    table = "TAB3138",
    query = list(
      Region = region_vekt,
      ContentsCode = "NR0105AH",
      Tid = "*"),
    quiet = TRUE) |>
    dplyr::transmute(ar = as.integer(år), BRP = value)

  # Totalt insamlat avfall (kg) = kg per invånare * antal invånare, dividerat med BRP (mnkr)
  avfall_brp_df <- avfall_df |>
    dplyr::filter(variabel_kort %in% c("Insamlat kommunalt avfall totalt, kg/invånare (justerat)",
                                       "Invånare totalt, antal")) |>
    tidyr::pivot_wider(names_from = variabel_kort, values_from = varde) |>
    dplyr::inner_join(brp_df, by = "ar") |>
    dplyr::mutate(insamlat_avfall_totalt = `Insamlat kommunalt avfall totalt, kg/invånare (justerat)` * `Invånare totalt, antal`,
                  avfallbrp = insamlat_avfall_totalt / BRP) |>
    dplyr::filter(!is.na(avfallbrp)) |>
    dplyr::select(ar, avfallbrp)

  if (returnera_data == TRUE) {
    assign(data_namm_brp, avfall_brp_df, envir = .GlobalEnv)
  }

  if (nrow(avfall_brp_df) == 0) {
    warning("Inga gemensamma år med avfallsdata (Kolada) och BRP (SCB) - diagrammet avfall/BRP skapas inte.",
            call. = FALSE)
  } else {

    diagramfilnamn <- paste0("avfall_BRP_", vald_region, "_ar_", min(avfall_brp_df$ar), "_", max(avfall_brp_df$ar), ".png")
    diagram_capt <- paste0("Källa: Avfall Sverige (via Kolada) och SCB\n",
                           "Bearbetning: Samhällsanalys, Region Dalarna\n",
                           "Diagramförklaring: Antal kilogram kommunalt avfall dividerat med BRP (miljoner kronor) i ", vald_region, ".\n",
                           "Total mängd avfall har beräknats som avfall per justerat invånarantal multiplicerat med antal invånare\n",
                           "(ej justerat), då justerat invånarantal saknas. Resultatet bör därför ses som en uppskattning.")

    gg_obj <- rddiagram::SkapaStapelDiagram(
      skickad_df = avfall_brp_df |> dplyr::mutate(ar = as.character(ar)),
      skickad_x_var = "ar",
      skickad_y_var = "avfallbrp",
      diagram_titel = paste0("Avfall/BRP i ", vald_region),
      output_mapp = utmapp,
      filnamn_diagram = diagramfilnamn,
      diagram_capt = diagram_capt,
      stodlinjer_avrunda_fem = TRUE,
      x_axis_lutning = 0,
      manual_y_axis_title = "Avfall (kg)/ BRP (miljoner kronor)",
      manual_color = diag_fargvekt,
      skriv_till_diagramfil = skriv_diagramfil)

    gg_list <- c(gg_list, list(gg_obj))
    names(gg_list)[[length(gg_list)]] <- diagramfilnamn |> stringr::str_remove(".png")
  }

  # Ta bort tidsbestämningen (t.ex. "_ar_2013_2024") ur objektnamnen, för t.ex. R-markdownrapporter
  if (ggobjektfilnamn_utan_tid == TRUE && length(gg_list) > 0) {
    names(gg_list) <- stringr::str_remove(names(gg_list), "_ar_\\d{4}(_\\d{4})?$")
  }

  if (returnera_figur == TRUE) return(gg_list)
}
