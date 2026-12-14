#' Diagram: sjukfall kopplade till stress (Försäkringskassan)
#'
#' Ett stapeldiagram över genomsnittligt antal pågående sjukfall per månad
#' med stressrelaterad diagnos (F43) per år och kön i valt län. För senaste
#' året är genomsnittet beräknat på de månader som finns hittills. Data
#' laddas automatiskt ned som Excelfil från Försäkringskassans öppna
#' statistik. Används i första hand i rapporten "Kvinnor och män i Dalarna".
#'
#' @param utmapp Mapp där figuren sparas. Måste finnas om
#'   `skriv_diagramfil = TRUE`.
#' @param region_vekt Vilket län (länskod, två siffror) som ska väljas. Ett
#'   län åt gången, inte riket.
#' @param skriv_diagramfil Skall figuren sparas.
#' @param returnera_data Skall data läggas i R-studios globala miljö.
#' @param returnera_figur Skall en lista med figuren returneras.
#' @param diag_fargvekt Vilka färger som ska användas i diagrammet (en per
#'   kön).
#' @param data_namm Namn på dataobjektet som läggs i globala miljön om
#'   `returnera_data = TRUE`.
#'
#' @return En namngiven lista med ett `ggplot`-objekt.
#' @export
diag_sjukfall_stress_forsakringskassan <- function(utmapp = rdverktyg::utskriftsmapp(),
                                                   region_vekt = "20",
                                                   skriv_diagramfil = TRUE,
                                                   returnera_data = FALSE,
                                                   returnera_figur = TRUE,
                                                   diag_fargvekt = rddiagram::diagramfarger("kon"),
                                                   data_namm = "stress_df") {
  
  utmapp <- intern_sakerstall_utmapp(utmapp, skriv_diagramfil)
  gg_list <- list()
  
  if (length(region_vekt) != 1 || nchar(region_vekt) != 2 || region_vekt == "00") {
    stop("`region_vekt` ska vara en länskod (två siffror, ej riket), ett län åt gången.", call. = FALSE)
  }
  
  # Månadsnamn på svenska oberoende av datorns språkinställning
  manader_lang <- c("januari", "februari", "mars", "april", "maj", "juni", "juli",
                    "augusti", "september", "oktober", "november", "december")
  
  # Pågående sjukfall med diagnos F43 (reaktion på svår stress)
  url <- "https://www.forsakringskassan.se/api/sprstatistikrapportera/public/v1/sjp-pagaende-sjukfall-diagnos-f43/SJPPagSjukfallDiagnosF43.xlsx"
  
  lan_namn <- rdverktyg::hamtaregion_kod_namn(region_vekt)$region
  
  # Länets totalrad (kommun = länet eller "Samtliga kommuner")
  stress_manad_df <- rdverktyg::hamta_excel_dataset_med_url(url, skippa_rader = 2) |>
    dplyr::filter(substr(Län, 1, 2) %in% region_vekt) |>
    dplyr::rename(Antal = `Antal pågående sjukfall`,
                  Andel_procent = `Andel pågående sjukfall (%)`) |>
    dplyr::select(-dplyr::any_of("kolumnnamn")) |>
    dplyr::mutate(Län = stringr::str_replace(Län, "^[^\\p{L}]*", ""),
                  Kommun = stringr::str_replace(Kommun, "^[^\\p{L}]*", ""),
                  Kommun = dplyr::if_else(Kommun == lan_namn, "Samtliga kommuner", Kommun)) |>
    dplyr::filter(Kommun == "Samtliga kommuner") |>
    # Antal görs om till tal först efter filtreringen: kommunraderna kan innehålla sekretessmarkeringar
    # (t.ex. "X"). Mellanslag som tusentalsavgränsare tas bort.
    dplyr::mutate(Antal = suppressWarnings(as.numeric(stringr::str_remove_all(as.character(Antal), "\\s"))))
  
  if (nrow(stress_manad_df) == 0) {
    stop("Ingen data från Försäkringskassan för region_vekt = \"", region_vekt, "\".", call. = FALSE)
  }
  
  if (any(is.na(stress_manad_df$Antal))) {
    warning(sum(is.na(stress_manad_df$Antal)), " månadsvärden för länet saknas eller kunde inte tolkas som tal - ",
            "årsmedelvärdet blir NA för berörda år.", call. = FALSE)
  }
  
  # Senaste månad i senaste året, för diagramförklaringen
  senaste_ar <- max(as.integer(stress_manad_df$År))
  senaste_manad <- stress_manad_df |>
    dplyr::filter(as.integer(År) == senaste_ar) |>
    dplyr::pull(Månad) |>
    as.integer() |>
    max()
  
  # Genomsnittligt antal pågående sjukfall per år
  stress_df <- stress_manad_df |>
    dplyr::group_by(År, Län, Kön) |>
    dplyr::summarise(Antal_medel = mean(Antal), .groups = "drop")
  
  if (returnera_data == TRUE) {
    assign(data_namm, stress_df, envir = .GlobalEnv)
  }
  
  vald_region <- rdverktyg::skapa_kortnamn_lan(unique(stress_df$Län))
  
  diagram_capt <- paste0("Källa: Försäkringskassan.\n",
                         "Bearbetning: Samhällsanalys, Region Dalarna.\n",
                         "Diagramförklaring: Data för ", senaste_ar, " till och med ", manader_lang[senaste_manad], ".")
  diagramtitel <- paste0("Genomsnittligt antal pågående sjukfall kopplade till stress i ", vald_region)
  diagramfilnamn <- paste0("Antal_stress_", vald_region, ".png")
  
  gg_obj <- rddiagram::SkapaStapelDiagram(
    skickad_df = stress_df |>
      dplyr::filter(Kön != "Kvinnor och män") |>
      dplyr::mutate(Kön = tolower(Kön),
                    År = as.character(År)),
    skickad_x_var = "År",
    skickad_y_var = "Antal_medel",
    skickad_x_grupp = "Kön",
    x_axis_lutning = 45,
    manual_x_axis_text_hjust = 1,
    manual_x_axis_text_vjust = 1,
    manual_y_axis_title = "",
    manual_color = diag_fargvekt,
    stodlinjer_avrunda_fem = TRUE,
    diagram_titel = diagramtitel,
    diagram_capt = diagram_capt,
    output_mapp = utmapp,
    filnamn_diagram = diagramfilnamn,
    skriv_till_diagramfil = skriv_diagramfil)
  
  gg_list <- c(gg_list, list(gg_obj))
  names(gg_list)[[length(gg_list)]] <- diagramfilnamn |> stringr::str_remove(".png")
  
  if (returnera_figur == TRUE) return(gg_list)
}