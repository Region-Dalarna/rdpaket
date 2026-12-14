#' Diagram: startade sjukfall per bransch (Försäkringskassan)
#'
#' Ett stapeldiagram över antal startade sjukfall per 1000
#' förvärvsarbetande per bransch (SNI nivå 1) och kön senaste år, för riket
#' eller valt län. Data laddas automatiskt ned som Excelfil från
#' Försäkringskassans öppna statistik. Används i första hand i rapporten
#' "Kvinnor och män i Dalarna".
#'
#' @param utmapp Mapp där figuren sparas. Måste finnas om
#'   `skriv_diagramfil = TRUE`.
#' @param region_vekt Vilken region som ska väljas: "00" för riket eller en
#'   länskod (två siffror). En region åt gången.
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
diag_sjukfall_bransch_forsakringskassan <- function(utmapp = rdverktyg::utskriftsmapp(),
                                                    region_vekt = "00",
                                                    skriv_diagramfil = TRUE,
                                                    returnera_data = FALSE,
                                                    returnera_figur = TRUE,
                                                    diag_fargvekt = rddiagram::diagramfarger("kon"),
                                                    data_namm = "startade_sjukfall_bransch_df") {
  
  utmapp <- intern_sakerstall_utmapp(utmapp, skriv_diagramfil)
  gg_list <- list()
  
  if (length(region_vekt) != 1 || nchar(region_vekt) != 2) {
    stop("`region_vekt` ska vara \"00\" (riket) eller en länskod (två siffror), en åt gången.", call. = FALSE)
  }
  
  # Startade sjukfall per sektor och bransch (nivå 1), län och riket
  url <- "https://www.forsakringskassan.se/api/sprstatistikrapportera/public/v1/sjp-bransch-sektor/SJPSEKTORBRANSCHBRA1LAN.xlsx"
  
  sjukfall_df <- rdverktyg::hamta_excel_dataset_med_url(url, skippa_rader = 2)
  
  # Riket heter "Riket", länen börjar med länskoden (t.ex. "20 Dalarnas län")
  if (region_vekt == "00") {
    sjukfall_df <- sjukfall_df |> dplyr::filter(Län == "Riket")
  } else {
    sjukfall_df <- sjukfall_df |> dplyr::filter(substr(Län, 1, 2) == region_vekt)
  }
  
  antal_sjukfall_bransch_df <- sjukfall_df |>
    dplyr::filter(`Bransch nivå 1` != "Samtliga branscher",
                  Kön != "Kvinnor och män") |>
    dplyr::filter(År == max(År)) |>
    dplyr::rename(Bransch = `Bransch nivå 1`,
                  Antal_startade_sjukfall = `Antal startade sjukfall per 1000 förvärvsarbetande`) |>
    dplyr::select(År, Kön, Bransch, Län, Antal_startade_sjukfall) |>
    dplyr::mutate(
      Län = stringr::str_replace(Län, "^[^\\p{L}]*", "") |>
        rdverktyg::skapa_kortnamn_lan(byt_ut_riket_mot_sverige = TRUE),
      # Mellanslag (tusentalsavgränsare) tas bort; sekretessmarkeringar blir NA
      Antal_startade_sjukfall = suppressWarnings(as.numeric(
        stringr::str_remove_all(as.character(Antal_startade_sjukfall), "\\s"))),
      # Kortare branschnamn; branscher som inte finns i listan behåller sitt namn
      Bransch = dplyr::case_when(
        Bransch == "A-Jordbruk, skogsbruk och fiske" ~ "Jord- och skogsbruk",
        Bransch == "B-Utvinning av mineral" ~ "Utvinning",
        Bransch == "C-Tillverkning" ~ "Tillverkning",
        Bransch == "D-Försörjning av el, gas, värme och kyla" ~ "Elförsörjning m.m.",
        Bransch == "E-Vattenförsörjning; avloppsrening, avfallshantering och sanering" ~ "Vattenförsörjning, avfallshantering m.m.",
        Bransch == "F-Byggverksamhet" ~ "Bygg",
        Bransch == "G-Handel; reparation av motorfordon och motorcyklar" ~ "Handel",
        Bransch == "H-Transport och magasinering" ~ "Transport",
        Bransch == "I-Hotell- och restaurangverksamhet" ~ "Hotell- och restaurang",
        Bransch == "J-Informations- och kommunikationsverksamhet" ~ "IT och kommunikation",
        Bransch == "K-Finans- och försäkringsverksamhet" ~ "Finans- och försäkring",
        Bransch == "L-Fastighetsverksamhet" ~ "Fastighet",
        Bransch == "M-Verksamhet inom juridik, ekonomi, vetenskap och teknik" ~ "Juridik, ekonomi m.m.",
        Bransch == "N-Uthyrning, fastighetsservice, resetjänster och andra stödtjänster" ~ "Diverse stödtjänster",
        Bransch == "O-Offentlig förvaltning och försvar; obligatorisk socialförsäkring" ~ "Offentlig förvaltning",
        Bransch == "P-Utbildning" ~ "Utbildning",
        Bransch == "Q-Vård och omsorg; sociala tjänster" ~ "Vård och omsorg",
        Bransch == "R-Kultur, nöje och fritid" ~ "Kultur m.m.",
        Bransch == "S-Annan serviceverksamhet" ~ "Annan serviceverksamhet",
        TRUE ~ Bransch))
  
  if (nrow(antal_sjukfall_bransch_df) == 0) {
    stop("Ingen data från Försäkringskassan för region_vekt = \"", region_vekt, "\".", call. = FALSE)
  }
  
  if (any(is.na(antal_sjukfall_bransch_df$Antal_startade_sjukfall))) {
    warning(sum(is.na(antal_sjukfall_bransch_df$Antal_startade_sjukfall)),
            " värden saknas eller kunde inte tolkas som tal (t.ex. sekretess) - de visas inte i diagrammet ",
            "men nämns i diagramförklaringen.",
            call. = FALSE)
  }
  
  if (returnera_data == TRUE) {
    assign(data_namm, antal_sjukfall_bransch_df, envir = .GlobalEnv)
  }
  
  vald_region <- unique(antal_sjukfall_bransch_df$Län)
  senaste_ar <- max(antal_sjukfall_bransch_df$År)
  
  diagram_capt <- "Källa: Försäkringskassan.\nBearbetning: Samhällsanalys, Region Dalarna."
  
  # Branscher där värde saknas för både kvinnor och män (t.ex. sekretess) saknas helt i diagrammet
  # och skrivs därför ut i diagramförklaringen
  saknas_bransch <- antal_sjukfall_bransch_df |>
    dplyr::group_by(Bransch) |>
    dplyr::filter(all(is.na(Antal_startade_sjukfall))) |>
    dplyr::ungroup() |>
    dplyr::pull(Bransch) |>
    unique()
  
  if (length(saknas_bransch) > 0) {
    diagram_capt <- paste0(diagram_capt, "\n",
                           stringr::str_wrap(paste0("Diagramförklaring: Uppgift saknas för både kvinnor och män för ",
                                                    rdverktyg::list_komma_och(saknas_bransch), "."),
                                             width = 110))
  }
  diagramtitel <- paste0("Antal startade sjukfall per 1000 förvärvsarbetande i ", vald_region, " år ", senaste_ar)
  diagramfilnamn <- paste0("Startade_sjukfall_bransch",
                           if (region_vekt == "00") "" else paste0("_", vald_region),
                           ".png")
  
  gg_obj <- rddiagram::SkapaStapelDiagram(
    skickad_df = antal_sjukfall_bransch_df |>
      dplyr::filter(!is.na(Antal_startade_sjukfall)) |>
      dplyr::mutate(Bransch = stringr::str_wrap(Bransch, width = 30)),
    skickad_x_var = "Bransch",
    skickad_y_var = "Antal_startade_sjukfall",
    skickad_x_grupp = "Kön",
    manual_color = diag_fargvekt,
    diagram_titel = diagramtitel,
    diagram_capt = diagram_capt,
    manual_x_axis_text_vjust = 1,
    manual_x_axis_text_hjust = 1,
    manual_y_axis_title = "",
    x_axis_sort_value = TRUE,
    x_axis_lutning = 45,
    stodlinjer_avrunda_fem = TRUE,
    output_mapp = utmapp,
    filnamn_diagram = diagramfilnamn,
    skriv_till_diagramfil = skriv_diagramfil)
  
  gg_list <- c(gg_list, list(gg_obj))
  names(gg_list)[[length(gg_list)]] <- diagramfilnamn |> stringr::str_remove(".png")
  
  if (returnera_figur == TRUE) return(gg_list)
}