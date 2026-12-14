#' Diagram: valda ledamöter per kön (SCB)
#'
#' Upp till tre stapeldiagram över antal valda ledamöter per kön:
#' riksdagsledamöter per valår (hela riket), regionfullmäktigeledamöter i
#' Region Dalarna per valår och kommunfullmäktigeledamöter i Dalarnas
#' kommuner senaste valår. Fungerar för närvarande bara för Dalarna, eftersom
#' regionkoderna i SCB:s tabell för regionval skrivs olika för olika regioner.
#' Data laddas automatiskt ned från SCB:s öppna statistikdatabas (TAB3531,
#' TAB2589 och TAB1970).
#'
#' @param utmapp Mapp där figuren sparas. Måste finnas om
#'   `skriv_diagramfil = TRUE`.
#' @param skriv_diagramfil Skall figurerna sparas.
#' @param returnera_data Skall data läggas i R-studios globala miljö.
#' @param returnera_figur Skall en lista med figurer returneras.
#' @param diag_fargvekt Vilka färger som ska användas i diagrammen (en per
#'   kön).
#' @param typ_av_val Vilka val som ska visas, minst ett av "riksdag",
#'   "region" och "kommun". Ett diagram skapas per val.
#' @param data_namm_riksdag Namn på dataobjektet för riksdagsvalet som läggs
#'   i globala miljön om `returnera_data = TRUE`.
#' @param data_namm_region Namn på dataobjektet för regionvalet som läggs i
#'   globala miljön om `returnera_data = TRUE`.
#' @param data_namm_kommun Namn på dataobjektet för kommunvalet som läggs i
#'   globala miljön om `returnera_data = TRUE`.
#'
#' @return En namngiven lista med `ggplot`-objekt.
#' @export
diag_ledamoter_val_scb <- function(utmapp = rdverktyg::utskriftsmapp(),
                                   skriv_diagramfil = TRUE,
                                   returnera_data = FALSE,
                                   returnera_figur = TRUE,
                                   diag_fargvekt = rddiagram::diagramfarger("kon"),
                                   typ_av_val = c("riksdag", "region", "kommun"),
                                   data_namm_riksdag = "riksdagsval_df",
                                   data_namm_region = "regionval_df",
                                   data_namm_kommun = "kommunval_df") {

  utmapp <- intern_sakerstall_utmapp(utmapp, skriv_diagramfil)
  gg_list <- list()

  if (length(typ_av_val) == 0 || !all(typ_av_val %in% c("riksdag", "region", "kommun"))) {
    stop("`typ_av_val` ska innehålla minst ett av \"riksdag\", \"region\" och \"kommun\".", call. = FALSE)
  }

  diagram_capt <- "Källa: SCB:s öppna statistikdatabas.\nBearbetning: Samhällsanalys, Region Dalarna."

  # Hämtar antal ledamöter per kön (kvinnor och män) och summerar över partier
  hamta_ledamoter <- function(tabell, region, grupper) {
    df <- pxweb2r::pxweb2_get_data(
      table = tabell,
      query = list(
        Region = region,
        Parti = "*",
        Kon = c("1", "2"),
        ContentsCode = "*",
        Tid = "*"),
      quiet = TRUE)

    # Skydd mot att flera tabellinnehåll (t.ex. antal och andel) summeras ihop
    if (dplyr::n_distinct(df$tabellinnehåll) > 1) {
      stop("Fler än ett tabellinnehåll returnerades från SCB (", tabell, ") - välj ett specifikt ContentsCode.",
           call. = FALSE)
    }

    df |>
      dplyr::group_by(dplyr::across(dplyr::all_of(grupper))) |>
      dplyr::summarise(Antal = sum(value), .groups = "drop") |>
      dplyr::mutate(valår = as.character(valår))
  }

  # Stapeldiagram med kön som grupp (övriga inställningar, t.ex. textjustering, skickas via ...)
  skapa_diagram <- function(df, x_var, x_axis_lutning, diagramtitel, diagramfilnamn, ...) {
    rddiagram::SkapaStapelDiagram(
      skickad_df = df,
      skickad_x_var = x_var,
      skickad_y_var = "Antal",
      skickad_x_grupp = "kön",
      x_axis_lutning = x_axis_lutning,
      ...,
      manual_color = diag_fargvekt,
      diagram_titel = diagramtitel,
      diagram_capt = diagram_capt,
      stodlinjer_avrunda_fem = TRUE,
      output_mapp = utmapp,
      filnamn_diagram = diagramfilnamn,
      skriv_till_diagramfil = skriv_diagramfil)
  }

  # ========================================== Riksdagen (hela riket) ============================================
  if ("riksdag" %in% typ_av_val) {

    riksdagsval_df <- hamta_ledamoter("TAB3531", "Totalt för riket", c("kön", "valår"))

    if (returnera_data == TRUE) {
      assign(data_namm_riksdag, riksdagsval_df, envir = .GlobalEnv)
    }

    diagramfilnamn <- "Riksdagsledamoter.png"
    gg_obj <- skapa_diagram(riksdagsval_df, "valår", 0,
                            "Riksdagsledamöter per valår i Sverige", diagramfilnamn)

    gg_list <- c(gg_list, list(gg_obj))
    names(gg_list)[[length(gg_list)]] <- diagramfilnamn |> stringr::str_remove(".png")
  }

  # ========================================== Regionfullmäktige ============================================
  if ("region" %in% typ_av_val) {

    regionval_df <- hamta_ledamoter("TAB2589", "Region Dalarna", c("region", "kön", "valår"))

    if (returnera_data == TRUE) {
      assign(data_namm_region, regionval_df, envir = .GlobalEnv)
    }

    diagramfilnamn <- "Regionfullaktigeledamoter.png"
    gg_obj <- skapa_diagram(regionval_df, "valår", 0,
                            "Regionfullmäktigeledamöter per valår i Dalarna", diagramfilnamn)

    gg_list <- c(gg_list, list(gg_obj))
    names(gg_list)[[length(gg_list)]] <- diagramfilnamn |> stringr::str_remove(".png")
  }

  # ========================================== Kommunfullmäktige, senaste valår ============================================
  if ("kommun" %in% typ_av_val) {

    kommunval_df <- hamta_ledamoter("TAB1970", rdverktyg::hamtakommuner("20", tamedlan = FALSE, tamedriket = FALSE),
                                    c("region", "kön", "valår")) |>
      dplyr::filter(valår == max(valår))

    if (returnera_data == TRUE) {
      assign(data_namm_kommun, kommunval_df, envir = .GlobalEnv)
    }

    diagramfilnamn <- "Kommunfullmaktigeledamoter.png"
    gg_obj <- skapa_diagram(kommunval_df, "region", 45,
                            paste0("Kommunfullmäktigeledamöter i Dalarna ", max(kommunval_df$valår)),
                            diagramfilnamn,
                            manual_x_axis_text_vjust = 1,
                            manual_x_axis_text_hjust = 1)

    gg_list <- c(gg_list, list(gg_obj))
    names(gg_list)[[length(gg_list)]] <- diagramfilnamn |> stringr::str_remove(".png")
  }

  if (returnera_figur == TRUE) return(gg_list)
}
