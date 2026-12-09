#' Diagram: elproduktion (Kolada)
#'
#' Ett staplat stapeldiagram över elproduktion inom det geografiska området
#' för vald region över tid, uppdelat på vindkraft samt vattenkraft och
#' övrigt (total elproduktion minus vindkraft). Finns för riket, län och
#' kommuner, men data saknas ofta för mindre kommuner. Data laddas
#' automatiskt ned från Kolada (RKA), källa Energimyndigheten och SCB.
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
#' @param stodlinjer_avrunda_fem Avrunda stödlinjerna till jämna femtal. Sätt
#'   till `FALSE` om y-axeln får för täta stödlinjer.
#' @param ggobjektfilnamn_utan_tid Om `TRUE` tas årtalen bort ur namnet på
#'   ggplot-objektet i den returnerade listan (för t.ex. R-markdownrapporter).
#' @param data_namm Namn på dataobjektet som läggs i globala miljön om
#'   `returnera_data = TRUE`.
#'
#' @return En namngiven lista med ett `ggplot`-objekt.
#' @export
diag_energiproduktion_kolada <- function(utmapp = rdverktyg::utskriftsmapp(),
                                         region_vekt = "20",
                                         skriv_diagramfil = TRUE,
                                         returnera_data = FALSE,
                                         returnera_figur = TRUE,
                                         diag_fargvekt = rddiagram::diagramfarger("rus_sex"),
                                         tid = 2012:2100,
                                         stodlinjer_avrunda_fem = TRUE,
                                         ggobjektfilnamn_utan_tid = TRUE,
                                         data_namm = "elproduktion_df") {
  
  utmapp <- intern_sakerstall_utmapp(utmapp, skriv_diagramfil)
  gg_list <- list()
  
  if (length(region_vekt) != 1) stop("`region_vekt` får bara innehålla en region.", call. = FALSE)
  
  elproduktion_df <- rdverktyg::hamta_kolada_df(kpi = c("N45926", "N45904", "N45927", "N45952"),
                                                region_vekt, valda_ar = tid)
  
  if (nrow(elproduktion_df) == 0) {
    stop("Ingen data från Kolada för region_vekt = \"", region_vekt, "\" och valda år (tid).", call. = FALSE)
  }
  
  # Kortare variabelnamn
  elproduktion_df <- elproduktion_df |>
    dplyr::mutate(variabel_kort = dplyr::case_when(
      variabelkod == "N45926" ~ "Totalt",
      variabelkod == "N45904" ~ "Vindkraft",
      variabelkod == "N45927" ~ "Vattenkraft",
      variabelkod == "N45952" ~ "Solkraft")) |>
    dplyr::select(ar, region, variabel_kort, varde) |>
    tidyr::pivot_wider(names_from = variabel_kort, values_from = varde)
  
  # Nyckeltal som helt saknas för regionen (vanligt i mindre kommuner) läggs till som NA
  for (kolumn in c("Totalt", "Vindkraft", "Vattenkraft", "Solkraft")) {
    if (!kolumn %in% names(elproduktion_df)) elproduktion_df[[kolumn]] <- NA_real_
  }
  
  elproduktion_df <- elproduktion_df |>
    dplyr::mutate(Övrigt = Totalt - Vindkraft - Vattenkraft - Solkraft,
                  `Vattenkraft och övrigt` = Totalt - Vindkraft) |>
    tidyr::pivot_longer(cols = c(Totalt, Vindkraft, Vattenkraft, Solkraft, Övrigt, `Vattenkraft och övrigt`),
                        names_to = "variabel_kort", values_to = "varde")
  
  if (returnera_data == TRUE) {
    assign(data_namm, elproduktion_df, envir = .GlobalEnv)
  }
  
  # Diagramdata: vindkraft samt vattenkraft och övrigt (staplas till total)
  diagram_df <- elproduktion_df |>
    dplyr::filter(variabel_kort %in% c("Vindkraft", "Vattenkraft och övrigt"),
                  !is.na(varde)) |>
    dplyr::mutate(varde = varde / 1000,
                  ar = as.character(ar))
  
  if (nrow(diagram_df) == 0) {
    stop("Kolada saknar data för vindkraft och/eller total elproduktion för region_vekt = \"", region_vekt,
         "\" (vanligt för mindre kommuner).", call. = FALSE)
  }
  
  if (any(diagram_df$varde < 0)) {
    warning("Vattenkraft och övrigt blir negativ för något år (vindkraft större än total elproduktion). ",
            "Kontrollera data i Kolada.", call. = FALSE)
  }
  
  vald_region <- unique(diagram_df$region)
  
  diagram_titel <- paste0("Elproduktion i ", vald_region)
  diagramfilnamn <- paste0("elproduktion_", vald_region, "_ar_", min(diagram_df$ar), "_", max(diagram_df$ar), ".png")
  diagram_capt <- paste0("Källa: Energimyndigheten och SCB (via Kolada)\n",
                         "Bearbetning: Samhällsanalys, Region Dalarna\n",
                         "Diagramförklaring: Elproduktion inom det geografiska områdets gränser, oavsett producent.\n",
                         "Vattenkraft och övrigt har beräknats som skillnaden mellan total elproduktion och produktion från vindkraft.")
  
  gg_obj <- rddiagram::SkapaStapelDiagram(
    skickad_df = diagram_df,
    skickad_x_var = "ar",
    skickad_y_var = "varde",
    geom_position_stack = TRUE,
    skickad_x_grupp = "variabel_kort",
    diagram_titel = diagram_titel,
    output_mapp = utmapp,
    filnamn_diagram = diagramfilnamn,
    diagram_capt = diagram_capt,
    stodlinjer_avrunda_fem = stodlinjer_avrunda_fem,
    x_axis_lutning = 0,
    manual_y_axis_title = "MWh (tusental)",
    manual_color = diag_fargvekt,
    skriv_till_diagramfil = skriv_diagramfil)
  
  gg_list <- c(gg_list, list(gg_obj))
  names(gg_list)[[length(gg_list)]] <- diagramfilnamn |> stringr::str_remove(".png")
  
  # Ta bort tidsbestämningen (t.ex. "_ar_2012_2024") ur objektnamnet, för användning i t.ex. R-markdownrapporter
  if (ggobjektfilnamn_utan_tid == TRUE) {
    names(gg_list) <- stringr::str_remove(names(gg_list), "_ar_\\d{4}(_\\d{4})?$")
  }
  
  if (returnera_figur == TRUE) return(gg_list)
}