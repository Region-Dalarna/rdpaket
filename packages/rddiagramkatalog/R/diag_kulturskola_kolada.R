#' Diagram: andel elever i musik- eller kulturskola (Kolada)
#'
#' Ett stapeldiagram över andelen elever (6-19 år) i musik- eller
#' kulturskola per kön i valt läns kommuner senaste år. Data laddas
#' automatiskt ned från Kolada (RKA), källa SCB och Kulturrådet, nyckeltal
#' N09888.
#'
#' @param utmapp Mapp där figuren sparas. Måste finnas om
#'   `skriv_diagramfil = TRUE`.
#' @param region_vekt Vilket län (länskod, två siffror) vars kommuner ska
#'   jämföras. Ett län åt gången.
#' @param skriv_diagramfil Skall figuren sparas.
#' @param returnera_data Skall data läggas i R-studios globala miljö.
#' @param returnera_figur Skall en lista med figuren returneras.
#' @param diag_fargvekt Vilka färger som ska användas i diagrammet (en per
#'   kön).
#' @param tid Vilket år som ska visas (ett år, t.ex. `"2022"`). `"9999"` ger
#'   alltid senaste tillgängliga år. Är det valda året senare än senaste
#'   tillgängliga år stoppar funktionen och anger senaste möjliga år.
#' @param ggobjektfilnamn_utan_tid Om `TRUE` tas årtalet bort ur namnet på
#'   ggplot-objektet i den returnerade listan (för t.ex. R-markdownrapporter).
#' @param data_namm Namn på dataobjektet som läggs i globala miljön om
#'   `returnera_data = TRUE`.
#'
#' @return En namngiven lista med ett `ggplot`-objekt.
#' @export
diag_kulturskola_kolada <- function(utmapp = rdverktyg::utskriftsmapp(),
                                    region_vekt = "20",
                                    skriv_diagramfil = TRUE,
                                    returnera_data = FALSE,
                                    returnera_figur = TRUE,
                                    diag_fargvekt = rddiagram::diagramfarger("kon"),
                                    tid = "9999",
                                    ggobjektfilnamn_utan_tid = TRUE,
                                    data_namm = "andel_elever_kulturskola_df") {
  
  utmapp <- intern_sakerstall_utmapp(utmapp, skriv_diagramfil)
  gg_list <- list()
  
  tid <- as.character(tid)
  if (length(tid) != 1 || !stringr::str_detect(tid, "^\\d{4}$")) {
    stop("`tid` ska vara ett år (t.ex. \"2022\") eller \"9999\" för senaste år.", call. = FALSE)
  }
  
  if (length(region_vekt) != 1 || nchar(region_vekt) != 2) {
    stop("`region_vekt` ska vara en länskod (två siffror), ett län åt gången.", call. = FALSE)
  }
  
  vald_region <- rdverktyg::skapa_kortnamn_lan(rdverktyg::hamtaregion_kod_namn(region_vekt)$region)
  
  # Senaste år med värden, kommunerna i valt län
  andel_elever_kulturskola_df <- rdverktyg::hamta_kolada_df(
    kpi = "N09888",
    rdverktyg::hamtakommuner(region_vekt, tamedlan = FALSE, tamedriket = FALSE),
    valda_ar = 2000:2100) |>
    dplyr::filter(!is.na(varde))
  
  if (nrow(andel_elever_kulturskola_df) == 0) {
    stop("Ingen data från Kolada för kommunerna i ", vald_region, ".", call. = FALSE)
  }
  
  # Väljer år: "9999" ger senaste år, annars det angivna året
  senaste_tillgangliga_ar <- max(andel_elever_kulturskola_df$ar)
  
  if (tid == "9999") {
    valt_ar <- senaste_tillgangliga_ar
  } else if (as.integer(tid) > senaste_tillgangliga_ar) {
    stop("Valt år (tid = \"", tid, "\") är senare än senaste tillgängliga år i Kolada.\n",
         "Senaste möjliga år är ", senaste_tillgangliga_ar, " - använd tid = \"", senaste_tillgangliga_ar,
         "\" eller tid = \"9999\".", call. = FALSE)
  } else if (!as.integer(tid) %in% andel_elever_kulturskola_df$ar) {
    stop("Det finns ingen data i Kolada för år ", tid, ". Tillgängliga år är ",
         min(andel_elever_kulturskola_df$ar), "-", senaste_tillgangliga_ar, ".", call. = FALSE)
  } else {
    valt_ar <- as.integer(tid)
  }
  
  andel_elever_kulturskola_df <- andel_elever_kulturskola_df |>
    dplyr::filter(ar == valt_ar) |>
    dplyr::select(ar, region, kon, variabel, varde) |>
    dplyr::mutate(region = rdverktyg::skapa_kortnamn_lan(region, byt_ut_riket_mot_sverige = TRUE),
                  kon = dplyr::case_when(kon == "Män" ~ "Pojkar",
                                         kon == "Kvinnor" ~ "Flickor",
                                         TRUE ~ kon))
  
  if (returnera_data == TRUE) {
    assign(data_namm, andel_elever_kulturskola_df, envir = .GlobalEnv)
  }
  
  senaste_ar <- max(andel_elever_kulturskola_df$ar)
  
  diagram_titel <- paste0("Andel elever (6-19 år) i musik eller kulturskola i ", vald_region, " år ", senaste_ar)
  diagramfilnamn <- paste0("andel_kulturskola_", vald_region, "_ar_", senaste_ar, ".png")
  diagram_capt <- paste0("Källa: SCB och Kulturrådet (via Kolada)\n",
                         "Bearbetning: Samhällsanalys, Region Dalarna\n",
                         "Diagramförklaring: Av sekretesskäl har SCB avrundat till närmaste femtal på de könsuppdelade siffrorna\n",
                         "för antal unika deltagare i kulturskolan, vilket (eventuellt) medför skillnader mellan summeringen\n",
                         "av könen och de aggregerade siffrorna, som då inte alltid stämmer överens.")
  
  gg_obj <- rddiagram::SkapaStapelDiagram(
    skickad_df = andel_elever_kulturskola_df,
    skickad_x_var = "region",
    skickad_y_var = "varde",
    skickad_x_grupp = "kon",
    diagram_titel = diagram_titel,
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
    y_axis_100proc = TRUE,
    manual_y_axis_title = "procent",
    manual_color = diag_fargvekt,
    skriv_till_diagramfil = skriv_diagramfil)
  
  gg_list <- c(gg_list, list(gg_obj))
  names(gg_list)[[length(gg_list)]] <- diagramfilnamn |> stringr::str_remove(".png")
  
  # Ta bort tidsbestämningen (t.ex. "_ar_2024") ur objektnamnet, för användning i t.ex. R-markdownrapporter
  if (ggobjektfilnamn_utan_tid == TRUE) {
    names(gg_list) <- stringr::str_remove(names(gg_list), "_ar_\\d{4}(_\\d{4})?$")
  }
  
  if (returnera_figur == TRUE) return(gg_list)
}