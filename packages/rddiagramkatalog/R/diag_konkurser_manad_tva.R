#' Diagram: konkurser per månad (Tillväxtanalys)
#'
#' Linjediagram över konkurser per månad för vald region: de tre senaste åren
#' samt genomsnittet för femårsperioden dessförinnan. Ett diagram skapas per
#' region och variabel (antal konkurser respektive antal anställda berörda av
#' konkurser). Data laddas automatiskt ned från Tillväxtanalys
#' statistikdatabas.
#'
#' @param utmapp Mapp där figuren sparas. Måste finnas om
#'   `skriv_diagramfil = TRUE`.
#' @param region_vekt Vilka län (länskoder) som ska väljas. Ett diagram skapas
#'   per län.
#' @param skriv_diagramfil Skall figurerna sparas.
#' @param returnera_data Skall data läggas i R-studios globala miljö.
#' @param returnera_figur Skall en lista med figurer returneras.
#' @param diag_fargvekt Vilka färger som ska användas i diagrammen.
#' @param variabel_klartext Vilka variabler som ska hämtas: "Antal konkurser",
#'   "Antal anställda berörda av konkurser" eller "*" för båda.
#' @param data_namm Namn på dataobjektet som läggs i globala miljön om
#'   `returnera_data = TRUE`.
#'
#' @return En namngiven lista med `ggplot`-objekt.
#' @export
diag_konkurser_manad_tva <- function(utmapp = rdverktyg::utskriftsmapp(),
                               region_vekt = "20",
                               skriv_diagramfil = TRUE,
                               returnera_data = FALSE,
                               returnera_figur = TRUE,
                               diag_fargvekt = rddiagram::diagramfarger("rus_sex"),
                               variabel_klartext = "*",
                               data_namm = "konkurser_df") {
  
  utmapp <- rddiagramkatalog:::intern_sakerstall_utmapp(utmapp, skriv_diagramfil)
  source("https://raw.githubusercontent.com/Region-Dalarna/hamta_data/refs/heads/main/hamta_konkurser_manad_lan_variabel_konk_1996_tva.R")
  
  gg_list <- list()
  
  # Månadsnamn på svenska oberoende av datorns språkinställning (format "%b"/"%B" följer systemets locale)
  manader_kort <- c("jan", "feb", "mar", "apr", "maj", "jun", "jul", "aug", "sep", "okt", "nov", "dec")
  manader_lang <- c("januari", "februari", "mars", "april", "maj", "juni", "juli",
                    "augusti", "september", "oktober", "november", "december")
  
  # Källa: https://statistik.tillvaxtanalys.se/PxWeb/pxweb/sv/Tillv%C3%A4xtanalys%20statistikdatabas/
  # SCB har inte längre data för konkurser, så Tillväxtanalys data används istället
  konkurser_df <- hamta_konkurser_manad_lan_variabel_tva(
    region_vekt = region_vekt,
    variabel_klartext = variabel_klartext,
    manad_klartext = "*")
  
  konkurser_df <- konkurser_df |>
    dplyr::rename(tid = månad,
                  antal = matches("konkurser", ignore.case = TRUE)) |>
    dplyr::mutate(år = stringr::str_sub(tid, 1, 4),
                  manad_nr = as.integer(stringr::str_sub(tid, 6, 7)),
                  månad = manader_kort[manad_nr],
                  manad_long = manader_lang[manad_nr],
                  år_månad = paste0(år, " - ", månad),
                  månad_år = paste0(månad, " ", år)) |>
    dplyr::select(-tid, -manad_nr)
  
  if (returnera_data == TRUE) {
    assign(data_namm, konkurser_df, envir = .GlobalEnv)
  }
  
  senaste_ar_num <- as.numeric(max(konkurser_df$år))
  jmfr_ar <- as.character(senaste_ar_num - 2:0)   # de tre senaste åren
  medel_ar <- (senaste_ar_num - 7):(senaste_ar_num - 3)   # fem år dessförinnan
  jmfr_varnamn <- paste0("genomsnitt år ", min(medel_ar), "-", max(medel_ar))
  
  # Genomsnitt per månad för femårsperioden
  konkurser_medel <- konkurser_df |>
    dplyr::filter(år %in% as.character(medel_ar)) |>
    dplyr::group_by(månad, manad_long, regionkod, region, variabel) |>
    dplyr::summarise(Antal_berorda = sum(antal, na.rm = TRUE) / length(medel_ar), .groups = "drop") |>
    dplyr::mutate(år = jmfr_varnamn)
  
  # De tre senaste åren per månad, plus genomsnittet
  konkurser_jmfr <- konkurser_df |>
    dplyr::filter(år %in% jmfr_ar) |>
    dplyr::group_by(år, månad, manad_long, regionkod, region, variabel) |>
    dplyr::summarise(Antal_berorda = sum(antal), .groups = "drop") |>
    dplyr::bind_rows(konkurser_medel) |>
    dplyr::mutate(år = factor(år, levels = c(jmfr_varnamn, jmfr_ar)),
                  manad_long = factor(stringr::str_to_title(manad_long),
                                      levels = stringr::str_to_title(manader_lang)))
  
  diagram_capt <- "Källa: Tillväxtanalys\nBearbetning: Samhällsanalys, Region Dalarna"
  
  # Ett diagram per region och variabel
  kombinationer <- konkurser_jmfr |>
    dplyr::distinct(region, variabel)
  
  region_kort <- rdverktyg::skapa_kortnamn_lan(kombinationer$region)
  diagramfilnamn <- paste0(dplyr::if_else(kombinationer$variabel == "Antal anställda berörda av konkurser",
                                          "anstallda_berorda_konkurser_",
                                          "antal_konkurser_"),
                           region_kort, ".png")
  
  gg_list <- purrr::pmap(
    list(kombinationer$region, kombinationer$variabel, region_kort, diagramfilnamn),
    \(vald_region, vald_variabel, vald_region_kort, filnamn) {
      rddiagram::SkapaLinjeDiagram(
        skickad_df = konkurser_jmfr |>
          dplyr::filter(region == vald_region,
                        variabel == vald_variabel),
        skickad_x_var = "manad_long",
        skickad_y_var = "Antal_berorda",
        skickad_x_grupp = "år",
        berakna_index = FALSE,
        manual_color = diag_fargvekt,
        lagga_till_punkter = TRUE,
        diagram_titel = paste0(vald_variabel, " i ", vald_region_kort),
        diagram_capt = diagram_capt,
        output_mapp = utmapp,
        stodlinjer_avrunda_fem = TRUE,
        manual_y_axis_title = "Antal",
        filnamn_diagram = filnamn,
        skriv_till_diagramfil = skriv_diagramfil)
    }) |>
    purrr::set_names(diagramfilnamn |> stringr::str_remove(".png"))
  
  if (returnera_figur == TRUE) return(gg_list)
}
