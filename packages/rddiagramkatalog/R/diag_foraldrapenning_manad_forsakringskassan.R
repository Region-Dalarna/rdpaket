#' Diagram: föräldrapenning och vab per månad (Försäkringskassan)
#'
#' Två stapeldiagram över uttagna nettodagar per månad i valt län, uppdelat
#' på kön (facetter) och år: föräldrapenning respektive tillfällig
#' föräldrapenning (vab, efter månad när föräldern vabbade). De senaste
#' `antal_ar` åren visas. Data laddas automatiskt ned som Excelfiler från
#' Försäkringskassans öppna statistik.
#'
#' @param utmapp Mapp där figuren sparas. Måste finnas om
#'   `skriv_diagramfil = TRUE`.
#' @param region_vekt Vilket län (länskod, två siffror) som ska väljas. Ett
#'   län åt gången.
#' @param skriv_diagramfil Skall figurerna sparas.
#' @param diag_foraldrapenning Skapa diagram: nettodagar föräldrapenning per
#'   månad.
#' @param diag_vab Skapa diagram: nettodagar tillfällig föräldrapenning (vab)
#'   per månad.
#' @param returnera_data Skall data läggas i R-studios globala miljö.
#' @param returnera_figur Skall en lista med figurer returneras.
#' @param diag_fargvekt Vilka färger som ska användas i diagrammen (en per
#'   år).
#' @param antal_ar Hur många av de senaste åren som ska visas. Högst lika
#'   många som antalet färger i `diag_fargvekt`.
#' @param data_namm_foraldrapenning Namn på dataobjektet för föräldrapenning
#'   som läggs i globala miljön om `returnera_data = TRUE`.
#' @param data_namm_vab Namn på dataobjektet för vab som läggs i globala
#'   miljön om `returnera_data = TRUE`.
#'
#' @return En namngiven lista med `ggplot`-objekt.
#' @export
diag_foraldrapenning_manad_forsakringskassan <- function(utmapp = rdverktyg::utskriftsmapp(),
                                                         region_vekt = "20",
                                                         skriv_diagramfil = TRUE,
                                                         diag_foraldrapenning = TRUE,
                                                         diag_vab = TRUE,
                                                         returnera_data = FALSE,
                                                         returnera_figur = TRUE,
                                                         diag_fargvekt = rddiagram::diagramfarger("rus_sex"),
                                                         antal_ar = 6,
                                                         data_namm_foraldrapenning = "foraldrapenning_manad_df",
                                                         data_namm_vab = "vab_manad_df") {

  utmapp <- intern_sakerstall_utmapp(utmapp, skriv_diagramfil)
  gg_list <- list()

  if (length(region_vekt) != 1 || nchar(region_vekt) != 2 || region_vekt == "00") {
    stop("`region_vekt` ska vara en länskod (två siffror, ej riket), ett län åt gången.", call. = FALSE)
  }
  if (antal_ar > length(diag_fargvekt)) {
    stop("`antal_ar` (", antal_ar, ") är fler än antalet färger i `diag_fargvekt` (", length(diag_fargvekt), ").",
         call. = FALSE)
  }

  vald_region <- rdverktyg::skapa_kortnamn_lan(rdverktyg::hamtaregion_kod_namn(region_vekt)$region)

  # Månadsnamn (versal) som faktor i kalenderordning
  manader <- c("Januari", "Februari", "Mars", "April", "Maj", "Juni", "Juli",
               "Augusti", "September", "Oktober", "November", "December")

  # Källor: https://www.dataportal.se/datasets/547_12671, https://www.dataportal.se/datasets/547_14635
  url_foraldrapenning <- "https://www.forsakringskassan.se/api/sprstatistikrapportera/public/v1/fp-antal-mottagare-nettodagar-belopp-manad/FPAntalDagarBeloppManadLan.xlsx"
  url_vab <- "https://www.forsakringskassan.se/api/sprstatistikrapportera/public/v1/tfp-utb-ers/TfpVabErsUtbLanKommun.xlsx"

  # Hämtar en fil, väljer länets totalrad och gör om månad och nettodagar
  hamta_fk_manad <- function(url) {
    df <- rdverktyg::hamta_excel_dataset_med_url(url, skippa_rader = 2) |>
      dplyr::filter(substr(Län, 1, 2) == region_vekt,
                    Kommun == Län | Kommun == "Samtliga kommuner") |>
      dplyr::select(-dplyr::any_of("kolumnnamn"))

    if (nrow(df) == 0) {
      stop("Ingen länsdata från Försäkringskassan för region_vekt = \"", region_vekt, "\":\n", url, call. = FALSE)
    }

    df |>
      dplyr::mutate(År = as.integer(År),
                    Månad = factor(manader[as.integer(Månad)], levels = manader))
  }

  # Gör om nettodagar till tal (mellanslag tas bort) och varnar om något värde inte kan tolkas
  gor_om_till_tal <- function(x, vad) {
    tal <- suppressWarnings(as.numeric(stringr::str_remove_all(as.character(x), "\\s")))
    if (any(is.na(tal) & !is.na(x))) {
      warning(sum(is.na(tal) & !is.na(x)), " värden för ", vad, " kunde inte tolkas som tal.", call. = FALSE)
    }
    tal
  }

  # Gemensamma diagraminställningar: månad på x-axeln, år som grupp, en facett per kön
  skapa_manadsdiagram <- function(df, diagramtitel, diagram_capt, diagramfilnamn) {
    rddiagram::SkapaStapelDiagram(
      skickad_df = df,
      skickad_x_var = "Månad",
      skickad_y_var = "Nettodagar",
      skickad_x_grupp = "år",
      facet_scale = "fixed",
      facet_grp = "Kön",
      manual_color = diag_fargvekt,
      manual_x_axis_text_vjust = 1,
      manual_x_axis_text_hjust = 1,
      legend_rader = 1,
      facet_legend_bottom = TRUE,
      x_axis_lutning = 45,
      diagram_titel = diagramtitel,
      diagram_capt = diagram_capt,
      stodlinjer_avrunda_fem = TRUE,
      output_mapp = utmapp,
      filnamn_diagram = diagramfilnamn,
      skriv_till_diagramfil = skriv_diagramfil)
  }

  # ========================================== Föräldrapenning ============================================
  if (diag_foraldrapenning == TRUE) {

    foraldrapenning_df <- hamta_fk_manad(url_foraldrapenning) |>
      dplyr::rename(Antal_mottagare = `Antal mottagare`,
                    Andel_kon = `Andel nettodagar per kön`) |>
      dplyr::mutate(Nettodagar = gor_om_till_tal(Nettodagar, "nettodagar föräldrapenning"))

    if (returnera_data == TRUE) {
      assign(data_namm_foraldrapenning, foraldrapenning_df, envir = .GlobalEnv)
    }

    diagramfilnamn <- "foraldrapenning_manad.png"

    gg_obj <- skapa_manadsdiagram(
      df = foraldrapenning_df |>
        dplyr::filter(Kön != "Kvinnor och män",
                      År > max(År) - antal_ar) |>
        dplyr::mutate(år = as.character(År)),
      diagramtitel = paste0("Uttagna nettodagar av föräldrapenning i ", vald_region),
      diagram_capt = "Källa: Försäkringskassan.\nBearbetning: Samhällsanalys, Region Dalarna.",
      diagramfilnamn = diagramfilnamn)

    gg_list <- c(gg_list, list(gg_obj))
    names(gg_list)[[length(gg_list)]] <- diagramfilnamn |> stringr::str_remove(".png")
  }

  # ========================================== Tillfällig föräldrapenning (vab) ============================================
  if (diag_vab == TRUE) {

    vab_df <- hamta_fk_manad(url_vab) |>
      dplyr::rename(Antal_mottagare = `Antal mottagare`,
                    Nettodagar = `Antal nettodagar`) |>
      dplyr::mutate(Nettodagar = gor_om_till_tal(Nettodagar, "nettodagar vab"))

    if (returnera_data == TRUE) {
      assign(data_namm_vab, vab_df, envir = .GlobalEnv)
    }

    vab_diagram_df <- vab_df |>
      dplyr::filter(Kön != "Kvinnor och män",
                    Tidsperspektiv == "Månad när föräldern vabbade")

    diagramfilnamn <- "vab_manad.png"

    gg_obj <- skapa_manadsdiagram(
      df = vab_diagram_df |>
        dplyr::filter(År > max(År) - antal_ar) |>
        dplyr::mutate(år = as.character(År)),
      diagramtitel = paste0("Uttagna nettodagar av tillfällig föräldrapenning i ", vald_region),
      diagram_capt = "Källa: Försäkringskassan.\nBearbetning: Samhällsanalys, Region Dalarna.\nGäller månad när föräldern vabbade.",
      diagramfilnamn = diagramfilnamn)

    gg_list <- c(gg_list, list(gg_obj))
    names(gg_list)[[length(gg_list)]] <- diagramfilnamn |> stringr::str_remove(".png")
  }

  if (returnera_figur == TRUE) return(gg_list)
}
