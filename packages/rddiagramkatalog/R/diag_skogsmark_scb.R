#' Diagram: skyddad produktiv skogsmark (SCB)
#'
#' Två stapeldiagram över formellt skyddad produktiv skogsmark (utan
#' överlappande arealer) i vald region över tid: areal i hektar och andel av
#' den produktiva skogsmarken. Data laddas automatiskt ned från SCB:s öppna
#' statistikdatabas (TAB4308).
#'
#' @param utmapp Mapp där figuren sparas. Måste finnas om
#'   `skriv_diagramfil = TRUE`.
#' @param region Vilken region (regionkod) som ska väljas. En region åt gången.
#' @param skriv_diagramfil Skall figurerna sparas.
#' @param diag_areal Skapa diagram: areal skyddad produktiv skogsmark.
#' @param diag_andel Skapa diagram: andel skyddad produktiv skogsmark.
#' @param returnera_data Skall data läggas i R-studios globala miljö.
#' @param returnera_figur Skall en lista med figurer returneras.
#' @param diag_fargvekt Vilka färger som ska användas i diagrammen (första
#'   färgen används).
#' @param tid Vilka år som ska hämtas, t.ex. `c("2015", "2020")`. `"*"` ger
#'   alla tillgängliga år.
#' @param ggobjektfilnamn_utan_tid Om `TRUE` tas årtalen bort ur namnen på
#'   ggplot-objekten i den returnerade listan (för t.ex. R-markdownrapporter).
#' @param data_namm Namn på dataobjektet som läggs i globala miljön om
#'   `returnera_data = TRUE`.
#'
#' @return En namngiven lista med `ggplot`-objekt.
#' @export
diag_skogsmark_scb <- function(utmapp = rdverktyg::utskriftsmapp(),
                               region = "20",
                               skriv_diagramfil = TRUE,
                               diag_areal = TRUE,
                               diag_andel = TRUE,
                               returnera_data = FALSE,
                               returnera_figur = TRUE,
                               diag_fargvekt = rddiagram::diagramfarger("rus_sex"),
                               tid = "*",
                               ggobjektfilnamn_utan_tid = TRUE,
                               data_namm = "skogsmark_df") {

  utmapp <- intern_sakerstall_utmapp(utmapp, skriv_diagramfil)
  gg_list <- list()

  if (length(region) != 1) stop("`region` får bara innehålla en region.", call. = FALSE)

  # Formellt skyddad produktiv skogsmark, utan överlappande arealer
  skogsmark_df <- pxweb2r::pxweb2_get_data(
    table = "TAB4308",
    query = list(
      Region = region,
      Overlapp = "Utan överlappande arealer",
      TypSkogsmark = "Produktiv skogsmark",
      Former = "Formellt skyddad skogsmark",
      ContentsCode = "*",
      Tid = as.character(tid)),
    quiet = TRUE) |>
    dplyr::rename(regionkod = region_kod) |>
    tidyr::pivot_wider(names_from = tabellinnehåll, values_from = value)

  if (!all(c("Area i hektar", "Andel i procent") %in% names(skogsmark_df))) {
    stop("SCB:s tabell TAB4308 saknar kolumnerna \"Area i hektar\" och/eller \"Andel i procent\".\n",
         "Inlästa kolumner: ", paste(names(skogsmark_df), collapse = ", "), call. = FALSE)
  }

  # Tar bort onödiga variabler och ger kortare namn
  skogsmark_df <- skogsmark_df |>
    dplyr::select(-dplyr::any_of(c("Former", "Överlapp mellan former", "Typ av skogsmark"))) |>
    dplyr::rename(area_hektar = `Area i hektar`,
                  area_procent = `Andel i procent`)

  if (returnera_data == TRUE) {
    assign(data_namm, skogsmark_df, envir = .GlobalEnv)
  }

  vald_region <- rdverktyg::skapa_kortnamn_lan(unique(skogsmark_df$region))
  diagram_capt <- "Källa: SCB\nBearbetning: Samhällsanalys, Region Dalarna"

  # Areal skyddad produktiv skogsmark
  if (diag_areal == TRUE) {

    areal_df <- skogsmark_df |>
      dplyr::filter(!is.na(area_hektar)) |>
      dplyr::mutate(area_hektar = area_hektar / 1000)

    if (nrow(areal_df) == 0) stop("Ingen arealdata från SCB för valda år (tid).", call. = FALSE)

    diagramfilnamn <- paste0("areal_skyddad_skogsmark_", vald_region, "_ar_", min(areal_df$år), "_", max(areal_df$år), ".png")

    gg_obj <- rddiagram::SkapaStapelDiagram(
      skickad_df = areal_df,
      skickad_x_var = "år",
      skickad_y_var = "area_hektar",
      diagram_titel = paste0("Areal skyddad produktiv skogsmark i ", vald_region),
      diagram_capt = diagram_capt,
      x_axis_lutning = 0,
      manual_color = diag_fargvekt[1],
      manual_y_axis_title = "Hektar (tusental)",
      output_mapp = utmapp,
      filnamn_diagram = diagramfilnamn,
      skriv_till_diagramfil = skriv_diagramfil)

    gg_list <- c(gg_list, list(gg_obj))
    names(gg_list)[[length(gg_list)]] <- diagramfilnamn |> stringr::str_remove(".png")
  }

  # Andel skyddad produktiv skogsmark
  if (diag_andel == TRUE) {

    andel_df <- skogsmark_df |>
      dplyr::filter(!is.na(area_procent))

    if (nrow(andel_df) == 0) stop("Ingen andelsdata från SCB för valda år (tid).", call. = FALSE)

    diagramfilnamn <- paste0("andel_skyddad_skogsmark_", vald_region, "_ar_", min(andel_df$år), "_", max(andel_df$år), ".png")

    gg_obj <- rddiagram::SkapaStapelDiagram(
      skickad_df = andel_df,
      skickad_x_var = "år",
      skickad_y_var = "area_procent",
      diagram_titel = paste0("Andel skyddad produktiv skogsmark i ", vald_region),
      diagram_capt = diagram_capt,
      x_axis_lutning = 0,
      manual_color = diag_fargvekt[1],
      manual_y_axis_title = "procent",
      output_mapp = utmapp,
      filnamn_diagram = diagramfilnamn,
      skriv_till_diagramfil = skriv_diagramfil)

    gg_list <- c(gg_list, list(gg_obj))
    names(gg_list)[[length(gg_list)]] <- diagramfilnamn |> stringr::str_remove(".png")
  }

  # Ta bort tidsbestämningen (t.ex. "_ar_2015_2024") ur objektnamnen, för t.ex. R-markdownrapporter
  if (ggobjektfilnamn_utan_tid == TRUE && length(gg_list) > 0) {
    names(gg_list) <- stringr::str_remove(names(gg_list), "_ar_\\d{4}(_\\d{4})?$")
  }

  if (returnera_figur == TRUE) return(gg_list)
}
