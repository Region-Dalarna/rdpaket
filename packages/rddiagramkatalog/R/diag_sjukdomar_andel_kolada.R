#' Diagram: andel med vissa sjukdomar/hälsotillstånd (Kolada)
#'
#' Två stapeldiagram per valt nyckeltal, uppdelat på kön: ett som jämför
#' samtliga län senaste år och ett över tid för valt län. Standard är
#' övervikt/fetma, BMI 25 eller högre (U01760), och psykisk påfrestning
#' (N01452) från Hälsa på lika villkor, men andra nyckeltal från Kolada kan
#' väljas. För U01760 och N01452 läggs en förklaring av nyckeltalet till
#' under diagrammet; fler kan anges med `capt_tillagg`. För U01760, som inte
#' finns för alla år, visas i diagrammet över tid bara första och senaste år
#' samt 2010, 2015 och 2020. Data laddas automatiskt ned från Kolada (RKA),
#' källa Folkhälsomyndigheten.
#'
#' @param utmapp Mapp där figuren sparas. Måste finnas om
#'   `skriv_diagramfil = TRUE`.
#' @param region_vekt Vilket län (länskod, två siffror) som ska visas över
#'   tid. Ett län åt gången.
#' @param skriv_diagramfil Skall figurerna sparas.
#' @param returnera_data Skall data läggas i R-studios globala miljö.
#' @param returnera_figur Skall en lista med figurer returneras.
#' @param diag_fargvekt Vilka färger som ska användas i diagrammen (en per
#'   kön).
#' @param kpi Vilka nyckeltal från Kolada som ska visas. Två diagram skapas
#'   per nyckeltal.
#' @param tid Vilka år som ska hämtas. Ett högt slutår ger alltid senaste
#'   tillgängliga år.
#' @param capt_tillagg Namngiven textvektor med förklaringar som läggs till
#'   under diagrammet för respektive nyckeltal, t.ex.
#'   `c(N12345 = "Avser ...")`. Kompletterar (och ersätter vid samma
#'   nyckeltal) de inbyggda förklaringarna för U01760 och N01452. `NULL` ger
#'   bara de inbyggda.
#' @param ggobjektfilnamn_utan_tid Om `TRUE` tas årtalen bort ur namnen på
#'   ggplot-objekten i den returnerade listan (för t.ex. R-markdownrapporter).
#' @param data_namm Namn på dataobjektet som läggs i globala miljön om
#'   `returnera_data = TRUE`.
#'
#' @return En namngiven lista med `ggplot`-objekt.
#' @export
diag_sjukdomar_andel_kolada <- function(utmapp = rdverktyg::utskriftsmapp(),
                                        region_vekt = "20",
                                        skriv_diagramfil = TRUE,
                                        returnera_data = FALSE,
                                        returnera_figur = TRUE,
                                        diag_fargvekt = rddiagram::diagramfarger("kon"),
                                        kpi = c("U01760", "N01452"),
                                        tid = 2000:2100,
                                        capt_tillagg = NULL,
                                        ggobjektfilnamn_utan_tid = TRUE,
                                        data_namm = "sjukdomar_andel_df") {

  utmapp <- intern_sakerstall_utmapp(utmapp, skriv_diagramfil)
  gg_list <- list()

  if (length(region_vekt) != 1 || nchar(region_vekt) != 2) {
    stop("`region_vekt` ska vara en länskod (två siffror), ett län åt gången.", call. = FALSE)
  }
  if (!is.null(capt_tillagg) && (is.null(names(capt_tillagg)) || any(names(capt_tillagg) == ""))) {
    stop("`capt_tillagg` måste vara en namngiven vektor, t.ex. c(N12345 = \"Avser ...\").", call. = FALSE)
  }

  vald_region <- rdverktyg::skapa_kortnamn_lan(rdverktyg::hamtaregion_kod_namn(region_vekt)$region,
                                               byt_ut_riket_mot_sverige = TRUE)

  sjukdomar_andel_df <- rdverktyg::hamta_kolada_df(kpi = kpi, rdverktyg::hamtaAllaLan(), valda_ar = tid) |>
    dplyr::select(ar, region, kon, variabelkod, variabel, varde) |>
    dplyr::mutate(region = rdverktyg::skapa_kortnamn_lan(region, byt_ut_riket_mot_sverige = TRUE))

  if (returnera_data == TRUE) {
    assign(data_namm, sjukdomar_andel_df, envir = .GlobalEnv)
  }

  # Förklaringar under diagrammen. capt_tillagg kompletterar, och ersätter vid samma nyckeltal.
  diagram_capt_bas <- "Källa: Folkhälsomyndigheten, Hälsa på lika villkor (HLV) (via Kolada)\nBearbetning: Samhällsanalys, Region Dalarna"
  capt_standard <- c(
    U01760 = paste0("Andelen räknas genom att ta antal enkätsvarande som beräknats ha ett BMI 25 eller högre dividerat\n",
                    "med det totala antalet som besvarat frågan. Extremvärden har exkluderats. 16 år och äldre, för 2020\n",
                    "och tidigare omfattas 16-84 år, data avser år T-3 till T (flerårsmedelvärden)."),
    N01452 = "Andel personer 16–84 år som uppger psykisk påfrestning. Data avser år T-3 till T (flerårsmedelvärden).")
  capt_alla <- c(capt_standard[!names(capt_standard) %in% names(capt_tillagg)], capt_tillagg)

  data_utan_na <- sjukdomar_andel_df |>
    dplyr::filter(!is.na(varde))

  saknas_kpi <- setdiff(kpi, unique(data_utan_na$variabelkod))
  if (length(saknas_kpi) > 0) {
    warning("Ingen data från Kolada för nyckeltal ", paste(saknas_kpi, collapse = ", "),
            " för valda år (tid) - inga diagram skapas för dessa.", call. = FALSE)
  }

  for (valt_kpi in intersect(kpi, unique(data_utan_na$variabelkod))) {

    kpi_df <- data_utan_na |>
      dplyr::filter(variabelkod == valt_kpi)

    # Nyckeltalets namn: text före första kommatecknet i Kolada-namnet
    kpi_namn <- kpi_df$variabel[1] |> stringr::str_remove(",.*")

    # Filnamn: ASCII, gemener, allt utom bokstäver och siffror ersätts med "_"
    variabel_fil <- kpi_namn |>
      stringi::stri_trans_general("Latin-ASCII") |>
      tolower() |>
      stringr::str_replace_all("[^a-z0-9]+", "_") |>
      stringr::str_remove_all("^_|_$")

    diagram_capt <- if (valt_kpi %in% names(capt_alla)) {
      paste0(diagram_capt_bas, "\n", capt_alla[[valt_kpi]])
    } else {
      diagram_capt_bas
    }

    # Samtliga län senaste år
    jmf_df <- kpi_df |>
      dplyr::filter(ar == max(ar))

    senaste_ar <- max(jmf_df$ar)
    diagramfilnamn <- paste0(variabel_fil, "_ar_", senaste_ar, ".png")

    gg_obj <- rddiagram::SkapaStapelDiagram(
      skickad_df = jmf_df,
      skickad_x_var = "region",
      skickad_y_var = "varde",
      skickad_x_grupp = "kon",
      manual_x_axis_text_vjust = 1,
      manual_x_axis_text_hjust = 1,
      x_axis_sort_value = TRUE,
      diagram_titel = paste0(kpi_namn, " år ", senaste_ar),
      output_mapp = utmapp,
      x_axis_sort_grp = 2,
      vand_sortering = TRUE,
      filnamn_diagram = diagramfilnamn,
      diagram_capt = diagram_capt,
      stodlinjer_avrunda_fem = TRUE,
      x_axis_lutning = 45,
      manual_y_axis_title = "procent",
      manual_color = diag_fargvekt,
      skriv_till_diagramfil = skriv_diagramfil)

    gg_list <- c(gg_list, list(gg_obj))
    names(gg_list)[[length(gg_list)]] <- diagramfilnamn |> stringr::str_remove(".png")

    # Valt län över tid
    tid_df <- kpi_df |>
      dplyr::filter(region == vald_region)

    # U01760 finns inte för alla år - visa första, sista och några emellan
    if (valt_kpi == "U01760" && nrow(tid_df) > 0) {
      tid_df <- tid_df |>
        dplyr::filter(ar %in% c(min(ar), max(ar), 2010, 2015, 2020))
    }

    tid_df <- tid_df |>
      dplyr::mutate(ar = as.character(ar))

    if (nrow(tid_df) == 0) {
      warning("Ingen data för ", vald_region, " för nyckeltal ", valt_kpi,
              " - diagrammet över tid skapas inte.", call. = FALSE)
      next
    }

    diagramfilnamn <- paste0(variabel_fil, "_", vald_region, "_ar_", min(tid_df$ar), "_", max(tid_df$ar), ".png")

    gg_obj <- rddiagram::SkapaStapelDiagram(
      skickad_df = tid_df,
      skickad_x_var = "ar",
      skickad_y_var = "varde",
      skickad_x_grupp = "kon",
      diagram_titel = paste0(kpi_namn, " i ", vald_region),
      output_mapp = utmapp,
      filnamn_diagram = diagramfilnamn,
      diagram_capt = diagram_capt,
      stodlinjer_avrunda_fem = FALSE,
      x_axis_lutning = 0,
      manual_y_axis_title = "procent",
      manual_color = diag_fargvekt,
      skriv_till_diagramfil = skriv_diagramfil)

    gg_list <- c(gg_list, list(gg_obj))
    names(gg_list)[[length(gg_list)]] <- diagramfilnamn |> stringr::str_remove(".png")
  }

  # Ta bort tidsbestämningen (t.ex. "_ar_2024" eller "_ar_2010_2024") ur objektnamnen, för t.ex. R-markdownrapporter
  if (ggobjektfilnamn_utan_tid == TRUE && length(gg_list) > 0) {
    names(gg_list) <- stringr::str_remove(names(gg_list), "_ar_\\d{4}(_\\d{4})?$")
  }

  if (returnera_figur == TRUE) return(gg_list)
}
