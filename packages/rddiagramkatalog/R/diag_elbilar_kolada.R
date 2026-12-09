#' Diagram: andel elbilar och laddhybrider (Kolada)
#'
#' Upp till tre staplade stapeldiagram över andelen elbilar och laddhybrider
#' av personbilarna i trafik den 31/12: valt län över tid, samtliga län
#' senaste år samt länets kommuner senaste år. Data laddas automatiskt ned
#' från Kolada (RKA), källa Trafikanalys och SCB, nyckeltal N07945 (elbilar)
#' och N07947 (laddhybrider).
#'
#' @param utmapp Mapp där figuren sparas. Måste finnas om
#'   `skriv_diagramfil = TRUE`.
#' @param region_vekt Vilket län (länskod, två siffror) som ska väljas. Ett
#'   län åt gången.
#' @param skriv_diagramfil Skall figurerna sparas.
#' @param diag_lan Skapa länsdiagram: valt län över tid (`diag_tid`) och
#'   jämförelse mellan samtliga län senaste år (`diag_jmf_senaste_ar`).
#' @param diag_kommun Skapa kommundiagram: jämförelse mellan länets kommuner
#'   senaste år (kräver `diag_jmf_senaste_ar = TRUE`).
#' @param diag_tid Skapa diagram över tid för valt län.
#' @param diag_jmf_senaste_ar Skapa jämförelsediagram för senaste år.
#' @param returnera_data Skall data läggas i R-studios globala miljö.
#' @param returnera_figur Skall en lista med figurer returneras.
#' @param diag_fargvekt Vilka färger som ska användas i diagrammen.
#' @param tid Vilka år som ska hämtas. Ett högt slutår ger alltid senaste
#'   tillgängliga år.
#' @param ggobjektfilnamn_utan_tid Om `TRUE` tas årtalen bort ur namnen på
#'   ggplot-objekten i den returnerade listan (för t.ex. R-markdownrapporter).
#' @param data_namm_lan Namn på länsdataobjektet som läggs i globala miljön om
#'   `returnera_data = TRUE`.
#' @param data_namm_kommun Namn på kommundataobjektet som läggs i globala
#'   miljön om `returnera_data = TRUE`.
#'
#' @return En namngiven lista med `ggplot`-objekt.
#' @export
diag_elbilar_kolada <- function(utmapp = rdverktyg::utskriftsmapp(),
                                region_vekt = "20",
                                skriv_diagramfil = TRUE,
                                diag_lan = TRUE,
                                diag_kommun = FALSE,
                                diag_tid = TRUE,
                                diag_jmf_senaste_ar = TRUE,
                                returnera_data = FALSE,
                                returnera_figur = TRUE,
                                diag_fargvekt = rddiagram::diagramfarger("rus_sex"),
                                tid = 2012:2100,
                                ggobjektfilnamn_utan_tid = TRUE,
                                data_namm_lan = "elbilar_df",
                                data_namm_kommun = "elbilar_kommun_df") {
  
  utmapp <- intern_sakerstall_utmapp(utmapp, skriv_diagramfil)
  gg_list <- list()
  
  if (length(region_vekt) != 1 || nchar(region_vekt) != 2) {
    stop("`region_vekt` ska vara en länskod (två siffror), ett län åt gången.", call. = FALSE)
  }
  
  vald_region <- rdverktyg::skapa_kortnamn_lan(rdverktyg::hamtaregion_kod_namn(region_vekt)$region,
                                               byt_ut_riket_mot_sverige = TRUE)
  
  diagram_capt <- paste0("Källa: Trafikanalys och SCB (via Kolada)\n",
                         "Bearbetning: Samhällsanalys, Region Dalarna\n",
                         "Diagramförklaring: Andelen personbilar i trafik den 31/12.")
  
  # Hämtar elbilar och laddhybrider för valda regioner och ger kortare variabelnamn
  hamta_elbilar <- function(regionkoder) {
    rdverktyg::hamta_kolada_df(kpi = c("N07945", "N07947"), regionkoder, valda_ar = tid) |>
      dplyr::mutate(variabel_kort = dplyr::case_when(
        variabelkod == "N07945" ~ "Elbilar",
        variabelkod == "N07947" ~ "Laddhybrider")) |>
      dplyr::select(ar, region, variabel_kort, varde) |>
      dplyr::mutate(region = rdverktyg::skapa_kortnamn_lan(region, byt_ut_riket_mot_sverige = TRUE))
  }
  
  # Staplat stapeldiagram, jämförelse mellan regioner senaste år
  skapa_jmf_diagram <- function(df, diagram_titel, diagramfilnamn) {
    rddiagram::SkapaStapelDiagram(
      skickad_df = df,
      skickad_x_var = "region",
      skickad_y_var = "varde",
      geom_position_stack = TRUE,
      skickad_x_grupp = "variabel_kort",
      diagram_titel = diagram_titel,
      manual_x_axis_text_vjust = 1,
      manual_x_axis_text_hjust = 1,
      output_mapp = utmapp,
      filnamn_diagram = diagramfilnamn,
      x_axis_sort_value = TRUE,
      diagram_capt = diagram_capt,
      stodlinjer_avrunda_fem = TRUE,
      x_axis_lutning = 45,
      manual_y_axis_title = "procent",
      manual_color = diag_fargvekt,
      skriv_till_diagramfil = skriv_diagramfil)
  }
  
  # ========================================== Län ============================================
  if (diag_lan == TRUE && (diag_tid == TRUE || diag_jmf_senaste_ar == TRUE)) {
    
    elbilar_df <- hamta_elbilar(rdverktyg::hamtaAllaLan())
    
    if (returnera_data == TRUE) {
      assign(data_namm_lan, elbilar_df, envir = .GlobalEnv)
    }
    
    # Valt län över tid, både elbilar och laddhybrider
    if (diag_tid == TRUE) {
      
      tid_df <- elbilar_df |>
        dplyr::filter(region == vald_region,
                      !is.na(varde)) |>
        dplyr::mutate(ar = as.character(ar))
      
      if (nrow(tid_df) == 0) {
        stop("Ingen data från Kolada för ", vald_region, " (region_vekt = \"", region_vekt, "\") och valda år (tid).", call. = FALSE)
      }
      
      diagramfilnamn <- paste0("elbilar_", vald_region, "_ar_", min(tid_df$ar), "_", max(tid_df$ar), ".png")
      
      gg_obj <- rddiagram::SkapaStapelDiagram(
        skickad_df = tid_df,
        skickad_x_var = "ar",
        skickad_y_var = "varde",
        geom_position_stack = TRUE,
        skickad_x_grupp = "variabel_kort",
        diagram_titel = paste0("Andelen elbilar och laddhybrider i ", vald_region),
        output_mapp = utmapp,
        filnamn_diagram = diagramfilnamn,
        diagram_capt = diagram_capt,
        stodlinjer_avrunda_fem = TRUE,
        x_axis_lutning = 0,
        manual_y_axis_title = "procent",
        manual_color = diag_fargvekt,
        skriv_till_diagramfil = skriv_diagramfil)
      
      gg_list <- c(gg_list, list(gg_obj))
      names(gg_list)[[length(gg_list)]] <- diagramfilnamn |> stringr::str_remove(".png")
    }
    
    # Samtliga län senaste år
    if (diag_jmf_senaste_ar == TRUE) {
      
      jmf_df <- elbilar_df |>
        dplyr::filter(!is.na(varde)) |>
        dplyr::filter(ar == max(ar))
      
      if (nrow(jmf_df) == 0) stop("Ingen länsdata från Kolada för valda år (tid).", call. = FALSE)
      
      senaste_ar <- max(jmf_df$ar)
      diagramfilnamn <- paste0("elbilar_Sverige_ar_", senaste_ar, ".png")
      
      gg_obj <- skapa_jmf_diagram(
        df = jmf_df,
        diagram_titel = paste0("Andelen elbilar och laddhybrider i Sverige år ", senaste_ar),
        diagramfilnamn = diagramfilnamn)
      
      gg_list <- c(gg_list, list(gg_obj))
      names(gg_list)[[length(gg_list)]] <- diagramfilnamn |> stringr::str_remove(".png")
    }
  }
  
  # ========================================== Kommun ============================================
  if (diag_kommun == TRUE && diag_jmf_senaste_ar == TRUE) {
    
    elbilar_kommun_df <- hamta_elbilar(rdverktyg::hamtakommuner(region_vekt, tamedlan = FALSE, tamedriket = FALSE))
    
    if (returnera_data == TRUE) {
      assign(data_namm_kommun, elbilar_kommun_df, envir = .GlobalEnv)
    }
    
    jmf_kommun_df <- elbilar_kommun_df |>
      dplyr::filter(!is.na(varde)) |>
      dplyr::filter(ar == max(ar))
    
    if (nrow(jmf_kommun_df) == 0) stop("Ingen kommundata från Kolada för valda år (tid).", call. = FALSE)
    
    senaste_ar_kommun <- max(jmf_kommun_df$ar)
    diagramfilnamn <- paste0("elbilar_kommun_", vald_region, "_ar_", senaste_ar_kommun, ".png")
    
    gg_obj <- skapa_jmf_diagram(
      df = jmf_kommun_df,
      diagram_titel = paste0("Andelen elbilar och laddhybrider i kommunerna i ", vald_region, " år ", senaste_ar_kommun),
      diagramfilnamn = diagramfilnamn)
    
    gg_list <- c(gg_list, list(gg_obj))
    names(gg_list)[[length(gg_list)]] <- diagramfilnamn |> stringr::str_remove(".png")
  }
  
  # Ta bort tidsbestämningen (t.ex. "_ar_2012_2024" eller "_ar_2024") ur objektnamnen, för t.ex. R-markdownrapporter
  if (ggobjektfilnamn_utan_tid == TRUE && length(gg_list) > 0) {
    names(gg_list) <- stringr::str_remove(names(gg_list), "_ar_\\d{4}(_\\d{4})?$")
  }
  
  if (returnera_figur == TRUE) return(gg_list)
}