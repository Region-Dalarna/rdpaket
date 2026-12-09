#' Diagram: areal betesmark (Kolada)
#'
#' Ett staplat stapeldiagram över arealen betesmark i vald region över tid,
#' uppdelad på slåtteräng och övrig betesmark. Övrig betesmark beräknas som
#' total betesmark (N00750) minus slåtteräng (N00751). Data laddas automatiskt
#' ned från Kolada (RKA), källa Jordbruksverket.
#'
#' @param utmapp Mapp där figuren sparas. Måste finnas om
#'   `skriv_diagramfil = TRUE`.
#' @param region Vilken region (regionkod) som ska väljas. En region åt gången.
#' @param skriv_diagramfil Skall figuren sparas.
#' @param returnera_data Skall data läggas i R-studios globala miljö.
#' @param returnera_figur Skall en lista med figuren returneras.
#' @param diag_fargvekt Vilka färger som ska användas i diagrammet.
#' @param tid Vilka år som ska hämtas. Ett högt slutår ger alltid senaste
#'   tillgängliga år.
#' @param ggobjektfilnamn_utan_tid Om `TRUE` tas årtalen bort ur namnet på
#'   ggplot-objektet i den returnerade listan (för t.ex. R-markdownrapporter).
#' @param data_namm Namn på dataobjektet som läggs i globala miljön om
#'   `returnera_data = TRUE`.
#'
#' @return En namngiven lista med ett `ggplot`-objekt.
#' @export
diag_betesmark_kolada <- function(utmapp = rdverktyg::utskriftsmapp(),
                                  region = "20",
                                  skriv_diagramfil = TRUE,
                                  returnera_data = FALSE,
                                  returnera_figur = TRUE,
                                  diag_fargvekt = rddiagram::diagramfarger("rus_sex"),
                                  tid = 2011:2100,
                                  ggobjektfilnamn_utan_tid = TRUE,
                                  data_namm = "betesmark_df") {

  utmapp <- intern_sakerstall_utmapp(utmapp, skriv_diagramfil)
  gg_list <- list()

  if (length(region) != 1) stop("`region` får bara innehålla en region.", call. = FALSE)

  betesmark_df <- rdverktyg::hamta_kolada_df(kpi = c("N00750", "N00751"), region, valda_ar = tid)

  # Kortare variabelnamn, beräknar övrig betesmark (total minus slåtteräng)
  betesmark_df <- betesmark_df |>
    dplyr::mutate(variabel_kort = dplyr::case_when(
      variabelkod == "N00750" ~ "Total betesmark",
      variabelkod == "N00751" ~ "Slåtteräng")) |>
    dplyr::select(ar, region, variabel_kort, varde) |>
    dplyr::mutate(region = rdverktyg::skapa_kortnamn_lan(region, byt_ut_riket_mot_sverige = TRUE)) |>
    tidyr::pivot_wider(names_from = variabel_kort, values_from = varde) |>
    dplyr::mutate(`Övrig betesmark` = `Total betesmark` - `Slåtteräng`) |>
    tidyr::pivot_longer(cols = c(`Total betesmark`, `Slåtteräng`, `Övrig betesmark`),
                        names_to = "variabel_kort", values_to = "varde")

  if (any(betesmark_df$varde[betesmark_df$variabel_kort == "Övrig betesmark"] < 0, na.rm = TRUE)) {
    warning("Övrig betesmark blir negativ för något år - slåtteräng är större än total betesmark. ",
            "Kontrollera att N00750 verkligen inkluderar slåtteräng.", call. = FALSE)
  }

  if (returnera_data == TRUE) {
    assign(data_namm, betesmark_df, envir = .GlobalEnv)
  }

  # Diagramdata: slåtteräng och övrig betesmark (staplas till total), år utan värde tas bort
  diagram_df <- betesmark_df |>
    dplyr::filter(variabel_kort != "Total betesmark",
                  !is.na(varde)) |>
    dplyr::mutate(ar = as.character(ar))

  if (nrow(diagram_df) == 0) {
    stop("Ingen data från Kolada för region = \"", region, "\" och valda år.", call. = FALSE)
  }

  vald_region <- unique(diagram_df$region)

  diagram_titel <- paste0("Arealen betesmark i ", vald_region)
  diagramfilnamn <- paste0("areal_betesmark_", vald_region, "_ar_",
                           min(diagram_df$ar), "_", max(diagram_df$ar), ".png")
  diagram_capt <- "Källa: Jordbruksverket (via Kolada)\nBearbetning: Samhällsanalys, Region Dalarna"

  gg_obj <- rddiagram::SkapaStapelDiagram(
    skickad_df = diagram_df,
    skickad_x_var = "ar",
    skickad_y_var = "varde",
    skickad_x_grupp = "variabel_kort",
    diagram_titel = diagram_titel,
    diagram_capt = diagram_capt,
    x_axis_lutning = 0,
    geom_position_stack = TRUE,
    stodlinjer_avrunda_fem = TRUE,
    manual_color = diag_fargvekt,
    manual_y_axis_title = "Hektar",
    output_mapp = utmapp,
    filnamn_diagram = diagramfilnamn,
    skriv_till_diagramfil = skriv_diagramfil)

  gg_list <- c(gg_list, list(gg_obj))
  names(gg_list)[[length(gg_list)]] <- diagramfilnamn |> stringr::str_remove(".png")

  # Ta bort tidsbestämningen (t.ex. "_ar_2011_2024") ur objektnamnet, för användning i t.ex. R-markdownrapporter
  if (ggobjektfilnamn_utan_tid == TRUE) {
    names(gg_list)[[length(gg_list)]] <- stringr::str_remove(diagramfilnamn, "_ar_\\d{4}_\\d{4}\\.png$")
  }

  if (returnera_figur == TRUE) return(gg_list)
}
