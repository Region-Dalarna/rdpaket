#' Diagram: disponibel inkomst per hushållstyp (SCB)
#'
#' Ett liggande stapeldiagram över disponibel inkomst per hushållstyp för
#' vald region och åldersgrupp, där första och senaste tillgängliga år
#' jämförs. Data laddas automatiskt ned från SCB:s öppna statistikdatabas
#' (TAB1492).
#'
#' @param utmapp Mapp där figuren sparas. Måste finnas om
#'   `skriv_diagramfil = TRUE`.
#' @param region_vekt Vilken region (regionkod) som ska väljas. En region åt
#'   gången.
#' @param skriv_diagramfil Skall figuren sparas.
#' @param returnera_data Skall data läggas i R-studios globala miljö.
#' @param returnera_figur Skall en lista med figuren returneras.
#' @param diag_fargvekt Vilka färger som ska användas i diagrammet.
#' @param inkomst_typ Vilket mått som ska visas. En åt gången: "Medianvärde,
#'   tkr", "Medelvärde, tkr", "Medelvärde, procent av samtliga hushåll" eller
#'   "Medianvärde, procent av samtliga hushåll".
#' @param alder Vilken åldersgrupp som ska visas. En åt gången: "18+ år",
#'   "18-29 år", "30-49 år", "50-64 år", "65+ år", "65-79 år", "66+ år" eller
#'   "80+ år".
#' @param data_namm Namn på dataobjektet som läggs i globala miljön om
#'   `returnera_data = TRUE`.
#'
#' @return En namngiven lista med ett `ggplot`-objekt.
#' @export
diag_disponibelinkomst_scb <- function(utmapp = rdverktyg::utskriftsmapp(),
                                       region_vekt = "20",
                                       skriv_diagramfil = TRUE,
                                       returnera_data = FALSE,
                                       returnera_figur = TRUE,
                                       diag_fargvekt = rddiagram::diagramfarger("rus_sex"),
                                       inkomst_typ = "Medianvärde, tkr",
                                       alder = "18+ år",
                                       data_namm = "disponibel_inkomst_df") {

  utmapp <- intern_sakerstall_utmapp(utmapp, skriv_diagramfil)
  gg_list <- list()

  if (length(region_vekt) != 1) stop("`region_vekt` får bara innehålla en region.", call. = FALSE)
  if (length(inkomst_typ) != 1) stop("`inkomst_typ` får bara innehålla ett mått.", call. = FALSE)
  if (length(alder) != 1) stop("`alder` får bara innehålla en åldersgrupp.", call. = FALSE)

  # Källa: https://www.statistikdatabasen.scb.se/pxweb/sv/ssd/START__HE__HE0110__HE0110G/TabVX4bDispInkN/
  disponibel_inkomst_df <- pxweb2r::pxweb2_get_data(
    table = "TAB1492",
    query = list(
      Region = region_vekt,
      Hushallstyp = "*",
      Alder = "*",
      ContentsCode = inkomst_typ,
      Tid = "*"),
    quiet = TRUE)

  # Värdekolumnen får namnet på valt mått (används som y-variabel i diagrammet)
  names(disponibel_inkomst_df)[names(disponibel_inkomst_df) == "value"] <- inkomst_typ

  hushallstyper <- c("ensamstående kvinnor utan barn", "ensamstående kvinnor med barn 0–19 år",
                     "ensamstående män utan barn", "ensamstående män med barn 0–19 år",
                     "sammanboende utan barn", "sammanboende med barn 0–19 år")

  disponibel_inkomst_df <- disponibel_inkomst_df |>
    dplyr::select(-dplyr::any_of(c("tabellinnehåll", "region_kod"))) |>
    dplyr::mutate(region = rdverktyg::skapa_kortnamn_lan(region, byt_ut_riket_mot_sverige = TRUE)) |>
    dplyr::filter(hushållstyp %in% hushallstyper,
                  ålder == alder) |>
    dplyr::filter(år %in% c(min(år), max(år)))

  if (nrow(disponibel_inkomst_df) == 0) {
    stop("Ingen data kvar efter filtrering på hushållstyp och ålder (alder = \"", alder, "\").\n",
         "Kontrollera att `alder` är korrekt angiven och att SCB inte har ändrat namnen på hushållstyperna.",
         call. = FALSE)
  }

  if (returnera_data == TRUE) {
    assign(data_namm, disponibel_inkomst_df, envir = .GlobalEnv)
  }

  diagram_capt <- "Källa: SCB:s öppna statistikdatabas.\nBearbetning: Samhällsanalys, Region Dalarna."
  diagramtitel <- paste0("Disponibel inkomst (", alder, ") i ", unique(disponibel_inkomst_df$region))
  diagramfilnamn <- paste0("disponibel_inkomst_",
                           alder |> stringr::str_remove_all(" år|\\+") |> stringr::str_replace_all("-", "_"),
                           ".png")

  gg_obj <- rddiagram::SkapaStapelDiagram(
    skickad_df = disponibel_inkomst_df,
    skickad_x_var = "hushållstyp",
    skickad_y_var = inkomst_typ,
    skickad_x_grupp = "år",
    x_axis_lutning = 0,
    manual_color = diag_fargvekt,
    diagram_titel = diagramtitel,
    diagram_capt = diagram_capt,
    stodlinjer_avrunda_fem = TRUE,
    diagram_liggande = TRUE,
    output_mapp = utmapp,
    filnamn_diagram = diagramfilnamn,
    skriv_till_diagramfil = skriv_diagramfil)

  gg_list <- c(gg_list, list(gg_obj))
  names(gg_list)[[length(gg_list)]] <- diagramfilnamn |> stringr::str_remove(".png")

  if (returnera_figur == TRUE) return(gg_list)
}
