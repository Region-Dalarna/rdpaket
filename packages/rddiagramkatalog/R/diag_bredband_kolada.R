#' Diagram: tillgång till bredband (Kolada)
#'
#' Ett stapeldiagram över andelen hushåll med tillgång till, eller möjlighet
#' att ansluta till, bredband om minst 1 Gbit/s (så kallade homes passed) i
#' vald region över tid. Data laddas automatiskt ned från Kolada (RKA), källa
#' Post- och telestyrelsen (PTS), nyckeltal N07918.
#'
#' @param utmapp Mapp där figuren sparas. Måste finnas om
#'   `skriv_diagramfil = TRUE`.
#' @param region_vekt Vilken region (regionkod) som ska väljas. En region åt
#'   gången.
#' @param skriv_diagramfil Skall figuren sparas.
#' @param returnera_data Skall data läggas i R-studios globala miljö.
#' @param returnera_figur Skall en lista med figuren returneras.
#' @param diag_fargvekt Vilka färger som ska användas i diagrammet.
#' @param tid Vilka år som ska hämtas. Ett högt slutår ger alltid senaste
#'   tillgängliga år.
#' @param ggobjektfilnamn_utan_tid Om `TRUE` tas årtalen bort ur namnet på
#'   ggplot-objektet i den returnerade listan (för t.ex. R-markdownrapporter).
#' @param data_namm Namn på dataobjektet som läggs i globala miljön om
#'   `returnera_data = TRUE`.
#'
#' @return En namngiven lista med ett `ggplot`-objekt.
#' @export
diag_bredband_kolada <- function(utmapp = rdverktyg::utskriftsmapp(),
                                 region_vekt = "20",
                                 skriv_diagramfil = TRUE,
                                 returnera_data = FALSE,
                                 returnera_figur = TRUE,
                                 diag_fargvekt = rddiagram::diagramfarger("rus_sex"),
                                 tid = 1900:2100,
                                 ggobjektfilnamn_utan_tid = TRUE,
                                 data_namm = "bredband_df") {
  
  utmapp <- intern_sakerstall_utmapp(utmapp, skriv_diagramfil)
  gg_list <- list()
  
  if (length(region_vekt) != 1) stop("`region_vekt` får bara innehålla en region.", call. = FALSE)
  
  bredband_df <- rdverktyg::hamta_kolada_df(kpi = "N07918", c(region_vekt, "00"), valda_ar = tid)
  
  if (returnera_data == TRUE) {
    assign(data_namm, bredband_df, envir = .GlobalEnv)
  }
  
  # Data för vald region (riket hämtas med men visas inte i diagrammet)
  diagram_df <- bredband_df |>
    dplyr::filter(regionkod == region_vekt,
                  !is.na(varde)) |>
    dplyr::mutate(ar = as.character(ar))
  
  if (nrow(diagram_df) == 0) {
    stop("Ingen data från Kolada för region_vekt = \"", region_vekt, "\" och valda år (tid).", call. = FALSE)
  }
  
  vald_region <- unique(diagram_df$region)
  
  diagram_titel <- paste0("Tillgång till bredband i ", vald_region)
  diagramfilnamn <- paste0("tillgang_bredband_", vald_region, "_ar_",
                           min(diagram_df$ar), "_", max(diagram_df$ar), ".png")
  diagram_capt <- paste0("Källa: Post- och telestyrelsen, PTS (via Kolada), bearbetning av Samhällsanalys, Region Dalarna\n",
                         "Diagramförklaring: Hushåll med tillgång till eller möjlighet att ansluta till bredband om minst 1 Gbit/s, andel (%),\n",
                         "så kallade homes passed")
  
  gg_obj <- rddiagram::SkapaStapelDiagram(
    skickad_df = diagram_df,
    skickad_x_var = "ar",
    skickad_y_var = "varde",
    diagram_titel = diagram_titel,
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
  
  # Ta bort tidsbestämningen (t.ex. "_ar_2015_2024") ur objektnamnet, för användning i t.ex. R-markdownrapporter
  if (ggobjektfilnamn_utan_tid == TRUE) {
    names(gg_list)[[length(gg_list)]] <- stringr::str_remove(diagramfilnamn, "_ar_\\d{4}_\\d{4}\\.png$")
  }
  
  if (returnera_figur == TRUE) return(gg_list)
}