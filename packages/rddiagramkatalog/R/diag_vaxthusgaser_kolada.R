#' Diagram: utsläpp av växthusgaser (Kolada)
#'
#' Två stapeldiagram över utsläpp av växthusgaser inom det geografiska
#' området: ett staplat diagram per utsläppskälla över tid för vald region,
#' och ett över utsläpp per invånare för vald region jämfört med riket. Data
#' laddas automatiskt ned från Kolada (RKA), som beräknat utsläppen med data
#' från Nationella emissionsdatabasen.
#'
#' @param utmapp Mapp där figuren sparas. Måste finnas om
#'   `skriv_diagramfil = TRUE`.
#' @param region_vekt Vilken region (regionkod, ej riket) som ska väljas. En
#'   region åt gången. Riket hämtas alltid med för jämförelse.
#' @param skriv_diagramfil Skall figurerna sparas.
#' @param diag_bransch Skapa diagram: utsläpp per källa över tid.
#' @param diag_per_invanare Skapa diagram: utsläpp per invånare jämfört med
#'   riket.
#' @param returnera_data Skall data läggas i R-studios globala miljö.
#' @param returnera_figur Skall en lista med figurer returneras.
#' @param diag_fargvekt Vilka färger som ska användas i diagrammen.
#' @param tid Vilka år som ska hämtas. Ett högt slutår ger alltid senaste
#'   tillgängliga år.
#' @param ggobjektfilnamn_utan_tid Om `TRUE` tas årtalen bort ur namnen på
#'   ggplot-objekten i den returnerade listan (för t.ex. R-markdownrapporter).
#' @param data_namm Namn på dataobjektet som läggs i globala miljön om
#'   `returnera_data = TRUE`.
#'
#' @return En namngiven lista med `ggplot`-objekt.
#' @export
diag_vaxthusgaser_kolada <- function(utmapp = rdverktyg::utskriftsmapp(),
                                     region_vekt = "20",
                                     skriv_diagramfil = TRUE,
                                     diag_bransch = TRUE,
                                     diag_per_invanare = TRUE,
                                     returnera_data = FALSE,
                                     returnera_figur = TRUE,
                                     diag_fargvekt = rddiagram::diagramfarger("rus_sex"),
                                     tid = 1900:2100,
                                     ggobjektfilnamn_utan_tid = TRUE,
                                     data_namm = "vaxthusgaser_df") {
  
  utmapp <- intern_sakerstall_utmapp(utmapp, skriv_diagramfil)
  gg_list <- list()
  
  if (length(region_vekt) != 1 || region_vekt == "00") {
    stop("`region_vekt` ska vara en region (ej riket, som alltid hämtas med), en åt gången.", call. = FALSE)
  }
  
  vaxthusgaser_df <- rdverktyg::hamta_kolada_df(
    kpi = c("N85533", "N85534", "N85538", "N85537", "N85536", "N85532", "N85535", "N07702", "N00401"),
    c(region_vekt, "00"),
    valda_ar = tid)
  
  # Kortare variabelnamn
  vaxthusgaser_df <- vaxthusgaser_df |>
    dplyr::select(-dplyr::any_of("kon")) |>
    dplyr::mutate(
      ar = as.integer(ar),
      variabel_kort = dplyr::case_when(
        variabelkod == "N07702" ~ "Totalt Utsläpp",
        variabelkod == "N85535" ~ "Arbetsmaskiner",
        variabelkod == "N85532" ~ "Egen uppvärmning",
        variabelkod == "N85536" ~ "El och fjärrvärme",
        variabelkod == "N85537" ~ "Industri",
        variabelkod == "N85538" ~ "Jordbruk",
        variabelkod == "N85533" ~ "Transporter",
        variabelkod == "N85534" ~ "Utrikes transporter",
        variabelkod == "N00401" ~ "Utsläpp per invånare"))
  
  if (returnera_data == TRUE) {
    assign(data_namm, vaxthusgaser_df, envir = .GlobalEnv)
  }
  
  vald_region <- vaxthusgaser_df |>
    dplyr::filter(regionkod == region_vekt) |>
    dplyr::pull(region) |>
    unique()
  
  if (length(vald_region) == 0) {
    stop("Ingen data från Kolada för region_vekt = \"", region_vekt, "\" och valda år (tid).", call. = FALSE)
  }
  
  diagram_capt <- paste0("Källa: RKA (Kolada) har beräknat utsläpp med data från den Nationella emissionsdatabasen\n",
                         "Bearbetning: Samhällsanalys, Region Dalarna\n",
                         "Diagramförklaring: Utsläpp av växthusgaser inom det geografiska området i ton CO2-ekvivalenter.")
  
  # Utsläpp per källa över tid (2005, 2010 och varje år från 2015)
  if (diag_bransch == TRUE) {
    
    bransch_df <- vaxthusgaser_df |>
      dplyr::filter(regionkod == region_vekt,
                    !variabel_kort %in% c("Utsläpp per invånare", "Totalt Utsläpp"),
                    !is.na(varde))
    
    if (nrow(bransch_df) == 0) stop("Ingen utsläppsdata per källa för valda år (tid).", call. = FALSE)
    
    bransch_df <- bransch_df |>
      dplyr::filter(ar %in% c(2005, 2010, 2015:max(bransch_df$ar))) |>
      dplyr::mutate(varde = varde / 1000,
                    ar = as.character(ar))
    
    antal_kallor <- dplyr::n_distinct(bransch_df$variabel_kort)
    if (antal_kallor > length(diag_fargvekt)) {
      warning("Diagrammet per källa har ", antal_kallor, " kategorier men `diag_fargvekt` bara ",
              length(diag_fargvekt), " färger.", call. = FALSE)
    }
    
    diagramfilnamn <- paste0("utslapp_bransch_", vald_region, "_ar_",
                             min(bransch_df$ar), "_", max(bransch_df$ar), ".png")
    
    gg_obj <- rddiagram::SkapaStapelDiagram(
      skickad_df = bransch_df,
      skickad_x_var = "ar",
      skickad_y_var = "varde",
      skickad_x_grupp = "variabel_kort",
      diagram_titel = paste0("Klimatpåverkande utsläpp i ", vald_region, " per källa"),
      output_mapp = utmapp,
      filnamn_diagram = diagramfilnamn,
      diagram_capt = diagram_capt,
      geom_position_stack = TRUE,
      legend_vand_ordning = TRUE,
      stodlinjer_avrunda_fem = TRUE,
      x_axis_lutning = 0,
      manual_y_axis_title = "Ton CO2 (tusental)",
      manual_color = diag_fargvekt,
      skriv_till_diagramfil = skriv_diagramfil)
    
    gg_list <- c(gg_list, list(gg_obj))
    names(gg_list)[[length(gg_list)]] <- diagramfilnamn |> stringr::str_remove(".png")
  }
  
  # Utsläpp per invånare, vald region och riket (1990, 2000, 2005, 2010 och varje år från 2015)
  if (diag_per_invanare == TRUE) {
    
    per_inv_df <- vaxthusgaser_df |>
      dplyr::filter(variabel_kort == "Utsläpp per invånare",
                    !is.na(varde))
    
    if (nrow(per_inv_df) == 0) stop("Ingen data för utsläpp per invånare för valda år (tid).", call. = FALSE)
    
    per_inv_df <- per_inv_df |>
      dplyr::filter(ar %in% c(1990, 2000, 2005, 2010, 2015:max(per_inv_df$ar))) |>
      dplyr::mutate(region = rdverktyg::skapa_kortnamn_lan(region, byt_ut_riket_mot_sverige = TRUE),
                    ar = as.character(ar))
    
    diagramfilnamn <- paste0("utslapp_per_capita_", vald_region, "_ar_",
                             min(per_inv_df$ar), "_", max(per_inv_df$ar), ".png")
    
    gg_obj <- rddiagram::SkapaStapelDiagram(
      skickad_df = per_inv_df,
      skickad_x_var = "ar",
      skickad_y_var = "varde",
      skickad_x_grupp = "region",
      diagram_titel = "Utsläpp per invånare",
      output_mapp = utmapp,
      filnamn_diagram = diagramfilnamn,
      diagram_capt = diagram_capt,
      stodlinjer_avrunda_fem = TRUE,
      x_axis_lutning = 0,
      manual_y_axis_title = "Ton CO2/invånare",
      manual_color = diag_fargvekt,
      skriv_till_diagramfil = skriv_diagramfil)
    
    gg_list <- c(gg_list, list(gg_obj))
    names(gg_list)[[length(gg_list)]] <- diagramfilnamn |> stringr::str_remove(".png")
  }
  
  # Ta bort tidsbestämningen (t.ex. "_ar_2005_2023") ur objektnamnen, för t.ex. R-markdownrapporter
  if (ggobjektfilnamn_utan_tid == TRUE && length(gg_list) > 0) {
    names(gg_list) <- stringr::str_remove(names(gg_list), "_ar_\\d{4}(_\\d{4})?$")
  }
  
  if (returnera_figur == TRUE) return(gg_list)
}