#' Diagram: vattendrag med god ekologisk status (Kolada)
#'
#' Två stapeldiagram över andelen vattendrag med god ekologisk status: ett
#' över tid för vald region, och ett som jämför alla län (om ett län valts)
#' eller länets kommuner (om en kommun valts) senaste år, där vald region och
#' riket respektive länet markeras. Data laddas automatiskt ned från Kolada
#' (RKA), källa VISS och Länsstyrelserna, nyckeltal N85052.
#'
#' @param utmapp Mapp där figuren sparas. Måste finnas om
#'   `skriv_diagramfil = TRUE`.
#' @param region_vekt Vilken region som ska väljas: en länskod (två siffror)
#'   eller en kommunkod (fyra siffror). En region åt gången.
#' @param skriv_diagramfil Skall figurerna sparas.
#' @param diag_tid Skapa diagram: vald region över tid.
#' @param diag_jmf_senaste_ar Skapa diagram: jämförelse mellan län
#'   (alternativt länets kommuner) senaste år.
#' @param returnera_data Skall data läggas i R-studios globala miljö.
#' @param returnera_figur Skall en lista med figurer returneras.
#' @param diag_fargvekt Vilka färger som ska användas i diagrammet över tid.
#' @param diag_fargvekt_fokus Vilka färger som ska användas i
#'   jämförelsediagrammet (tre färger: övriga, vald region, riket/länet).
#' @param tid Vilka år som ska hämtas. Ett högt slutår ger alltid senaste
#'   tillgängliga år.
#' @param ggobjektfilnamn_utan_tid Om `TRUE` tas årtalen bort ur namnen på
#'   ggplot-objekten i den returnerade listan (för t.ex. R-markdownrapporter).
#' @param data_namm_lan Namn på dataobjektet som läggs i globala miljön om
#'   `returnera_data = TRUE` och ett län valts.
#' @param data_namm_kommun Namn på dataobjektet som läggs i globala miljön om
#'   `returnera_data = TRUE` och en kommun valts.
#'
#' @return En namngiven lista med `ggplot`-objekt.
#' @export
diag_vatten_kolada <- function(utmapp = rdverktyg::utskriftsmapp(),
                               region_vekt = "20",
                               skriv_diagramfil = TRUE,
                               diag_tid = TRUE,
                               diag_jmf_senaste_ar = TRUE,
                               returnera_data = FALSE,
                               returnera_figur = TRUE,
                               diag_fargvekt = rddiagram::diagramfarger("rus_sex"),
                               diag_fargvekt_fokus = rddiagram::diagramfarger("rus_tre_fokus"),
                               tid = 2000:2100,
                               ggobjektfilnamn_utan_tid = TRUE,
                               data_namm_lan = "vatten_df",
                               data_namm_kommun = "vatten_kommun_df") {
  
  utmapp <- intern_sakerstall_utmapp(utmapp, skriv_diagramfil)
  gg_list <- list()
  
  if (length(region_vekt) != 1 || !nchar(region_vekt) %in% c(2, 4)) {
    stop("`region_vekt` ska vara en länskod (två siffror) eller en kommunkod (fyra siffror), en åt gången.",
         call. = FALSE)
  }
  
  ar_lan <- nchar(region_vekt) == 2
  
  diagram_capt <- paste0("Källa: VISS och Länsstyrelserna (via Kolada)\n",
                         "Bearbetning: Samhällsanalys, Region Dalarna\n",
                         "Diagramförklaring: Klassning görs successivt under en flerårscykel.\n",
                         "Nyckeltalet uppdateras eftersom och alla siffror utom det sista i en cykel bör ses som preliminära.")
  
  vald_region <- rdverktyg::skapa_kortnamn_lan(rdverktyg::hamtaregion_kod_namn(region_vekt)$region,
                                               byt_ut_riket_mot_sverige = TRUE)
  
  # Län: alla län hämtas (för jämförelsen). Kommun: länets kommuner samt länet.
  if (ar_lan) {
    jmf_regioner <- rdverktyg::hamtaAllaLan()
  } else {
    jmf_regioner <- rdverktyg::hamtakommuner(substr(region_vekt, 1, 2), tamedlan = TRUE, tamedriket = FALSE)
  }
  
  vatten_df <- rdverktyg::hamta_kolada_df(kpi = "N85052", jmf_regioner, valda_ar = tid) |>
    dplyr::mutate(region = rdverktyg::skapa_kortnamn_lan(region, byt_ut_riket_mot_sverige = TRUE))
  
  if (returnera_data == TRUE) {
    assign(ifelse(ar_lan, data_namm_lan, data_namm_kommun), vatten_df, envir = .GlobalEnv)
  }
  
  # Vald region över tid
  if (diag_tid == TRUE) {
    
    tid_df <- vatten_df |>
      dplyr::filter(region == vald_region,
                    !is.na(varde)) |>
      dplyr::mutate(ar = as.character(ar))
    
    if (nrow(tid_df) == 0) {
      stop("Ingen data från Kolada för ", vald_region, " (region_vekt = \"", region_vekt, "\") och valda år (tid).", call. = FALSE)
    }
    
    diagram_titel <- paste0("Andelen vattendrag med god ekologisk status i ", vald_region)
    diagramfilnamn <- paste0("vattendrag_", vald_region, "_ar_", min(tid_df$ar), "_", max(tid_df$ar), ".png")
    
    gg_obj <- rddiagram::SkapaStapelDiagram(
      skickad_df = tid_df,
      skickad_x_var = "ar",
      skickad_y_var = "varde",
      procent_0_100_10intervaller = TRUE,
      diagram_titel = diagram_titel,
      output_mapp = utmapp,
      filnamn_diagram = diagramfilnamn,
      diagram_capt = diagram_capt,
      x_axis_lutning = 0,
      manual_y_axis_title = "procent",
      manual_color = diag_fargvekt,
      skriv_till_diagramfil = skriv_diagramfil)
    
    gg_list <- c(gg_list, list(gg_obj))
    names(gg_list)[[length(gg_list)]] <- diagramfilnamn |> stringr::str_remove(".png")
  }
  
  # Jämför län (eller länets kommuner) senaste år
  if (diag_jmf_senaste_ar == TRUE) {
    
    jmf_df <- vatten_df |>
      dplyr::filter(!is.na(varde)) |>
      dplyr::filter(ar == max(ar))
    
    if (nrow(jmf_df) == 0) stop("Ingen data från Kolada för valda år (tid).", call. = FALSE)
    
    senaste_ar <- max(jmf_df$ar)
    
    if (ar_lan) {
      region_fokus <- "Sverige"
      diagramfilnamn <- paste0("vattendrag_Sverige_ar_", senaste_ar, ".png")
    } else {
      region_fokus <- rdverktyg::skapa_kortnamn_lan(rdverktyg::hamtaregion_kod_namn(substr(region_vekt, 1, 2))$region)
      diagramfilnamn <- paste0("vattendrag_kommun_", region_fokus, "_ar_", senaste_ar, ".png")
    }
    diagram_titel <- paste0("Andelen vattendrag med god ekologisk status i ", region_fokus, " år ", senaste_ar)
    
    gg_obj <- rddiagram::SkapaStapelDiagram(
      skickad_df = jmf_df |>
        dplyr::mutate(fokus = dplyr::case_when(region == vald_region ~ "1",
                                               region == region_fokus ~ "2",
                                               TRUE ~ "0")),
      skickad_x_var = "region",
      skickad_y_var = "varde",
      procent_0_100_10intervaller = TRUE,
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
      manual_color = diag_fargvekt_fokus,
      x_var_fokus = "fokus",
      skriv_till_diagramfil = skriv_diagramfil)
    
    gg_list <- c(gg_list, list(gg_obj))
    names(gg_list)[[length(gg_list)]] <- diagramfilnamn |> stringr::str_remove(".png")
  }
  
  # Ta bort tidsbestämningen (t.ex. "_ar_2010_2024" eller "_ar_2024") ur objektnamnen, för t.ex. R-markdownrapporter
  if (ggobjektfilnamn_utan_tid == TRUE && length(gg_list) > 0) {
    names(gg_list) <- stringr::str_remove(names(gg_list), "_ar_\\d{4}(_\\d{4})?$")
  }
  
  if (returnera_figur == TRUE) return(gg_list)
}