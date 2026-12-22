#' Diagram: andel aktiva låntagare på bibliotek (Kolada)
#'
#' Ett stapeldiagram över andelen aktiva låntagare på folkbibliotek per kön
#' i valt läns kommuner senaste år. Data laddas automatiskt ned från Kolada
#' (RKA), källa Kungliga biblioteket och SCB, nyckeltal N09809.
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
diag_bibliotek_lantagare_kolada <- function(utmapp = rdverktyg::utskriftsmapp(),
                                            region_vekt = "20",
                                            skriv_diagramfil = TRUE,
                                            returnera_data = FALSE,
                                            returnera_figur = TRUE,
                                            diag_fargvekt = rddiagram::diagramfarger("kon"),
                                            tid = "9999",
                                            ggobjektfilnamn_utan_tid = TRUE,
                                            data_namm = "andel_lantagare_bibliotek_df") {
  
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
  andel_lantagare_bibliotek_df <- rdverktyg::hamta_kolada_df(
    kpi = "N09809",
    rdverktyg::hamtakommuner(region_vekt, tamedlan = FALSE, tamedriket = FALSE),
    valda_ar = 2000:2100) |>
    dplyr::filter(!is.na(varde))
  
  if (nrow(andel_lantagare_bibliotek_df) == 0) {
    stop("Ingen data från Kolada för kommunerna i ", vald_region, ".", call. = FALSE)
  }
  
  # Väljer år: "9999" ger senaste år, annars det angivna året
  senaste_tillgangliga_ar <- max(andel_lantagare_bibliotek_df$ar)
  
  if (tid == "9999") {
    valt_ar <- senaste_tillgangliga_ar
  } else if (as.integer(tid) > senaste_tillgangliga_ar) {
    stop("Valt år (tid = \"", tid, "\") är senare än senaste tillgängliga år i Kolada.\n",
         "Senaste möjliga år är ", senaste_tillgangliga_ar, " - använd tid = \"", senaste_tillgangliga_ar,
         "\" eller tid = \"9999\".", call. = FALSE)
  } else if (!as.integer(tid) %in% andel_lantagare_bibliotek_df$ar) {
    stop("Det finns ingen data i Kolada för år ", tid, ". Tillgängliga år är ",
         min(andel_lantagare_bibliotek_df$ar), "-", senaste_tillgangliga_ar, ".", call. = FALSE)
  } else {
    valt_ar <- as.integer(tid)
  }
  
  andel_lantagare_bibliotek_df <- andel_lantagare_bibliotek_df |>
    dplyr::filter(ar == valt_ar) |>
    dplyr::select(ar, region, kon, variabel, varde) |>
    dplyr::mutate(region = rdverktyg::skapa_kortnamn_lan(region, byt_ut_riket_mot_sverige = TRUE))
  
  if (returnera_data == TRUE) {
    assign(data_namm, andel_lantagare_bibliotek_df, envir = .GlobalEnv)
  }
  
  senaste_ar <- max(andel_lantagare_bibliotek_df$ar)
  
  diagram_titel <- paste0("Andel aktiva låntagare på bibliotek i ", vald_region, " år ", senaste_ar)
  diagramfilnamn <- paste0("andel_lantagare_bibliotek_", vald_region, "_ar_", senaste_ar, ".png")
  diagram_capt <- paste0("Källa: Kungliga biblioteket och SCB (via Kolada)\n",
                         "Bearbetning: Samhällsanalys, Region Dalarna\n",
                         "Diagramförklaring: Antal aktiva låntagare på biblioteket dividerat med antal invånare totalt 31/12,\n",
                         "multiplicerat med 100. Med aktiva låntagare avses de som under året utfört minst en transaktion.\n",
                         "Avser endast folkbibliotek (skolbibliotek ingår inte, de kommuner som samredovisat\n",
                         "skolbibliotek med folkbiblioteken har streckats).")
  
  gg_obj <- rddiagram::SkapaStapelDiagram(
    skickad_df = andel_lantagare_bibliotek_df,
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