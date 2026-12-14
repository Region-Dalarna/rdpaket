#' Diagram: hushållens konsumtionsbaserade utsläpp (SEI)
#'
#' Tre diagram över hushållens konsumtionsbaserade utsläpp av växthusgaser
#' (kg koldioxidekvivalenter per person): jämförelse mellan län senaste år,
#' en tidsserie där utvalda regioner jämförs (index, första år = 100), samt
#' jämförelse mellan ett läns kommuner senaste år. Data kommer från
#' Konsumtionskompassen (Stockholm Environment Institute, SEI) och hämtas
#' från Region Dalarnas databas (tabellen `sei.konsumtionskompassen`) med
#' [rdpostgres::oppnadata_hamta()].
#'
#' @param utmapp Mapp där figurerna sparas. Måste finnas om
#'   `skriv_diagramfil = TRUE`.
#' @param region_vekt Vilka regioner (regionkoder) som ska visas i
#'   länsjämförelsen. `"*"` ger alla regioner i tabellen.
#' @param skriv_diagramfil Skall figurerna sparas.
#' @param diag_lan Skapa diagram: länsjämförelse senaste år och tidsserie.
#' @param diag_kommun Skapa diagram: kommunjämförelse för valt län senaste år.
#' @param returnera_data Skall data läggas i R-studios globala miljö.
#' @param returnera_figur Skall en lista med figurer returneras.
#' @param diag_fargvekt Vilka färger som ska användas i tidsserien (en per
#'   region i `jmf`).
#' @param diag_fargvekt_fokus Vilka färger som ska användas i
#'   jämförelsediagrammen (tre färger: övriga, fokusregion, Sverige).
#' @param jmf Vilka regioner (regionkoder) som ska jämföras i tidsserien.
#' @param lan_kommun Vilket län (länskod) vars kommuner ska jämföras.
#' @param fokus_region Vilken region (regionkod) som ska markeras i
#'   länsjämförelsen (utöver Sverige).
#' @param ggobjektfilnamn_utan_tid Om `TRUE` tas årtalen bort ur namnen på
#'   ggplot-objekten i den returnerade listan (för t.ex. R-markdownrapporter).
#' @param data_namm_lan Namn på dataobjektet för länsjämförelsen som läggs i
#'   globala miljön om `returnera_data = TRUE`.
#' @param data_namm_kommun Namn på dataobjektet för kommunjämförelsen som
#'   läggs i globala miljön om `returnera_data = TRUE`.
#'
#' @return En namngiven lista med `ggplot`-objekt.
#' @export
diag_utslapp_konsumtion_sei <- function(utmapp = rdverktyg::utskriftsmapp(),
                                        region_vekt = rdverktyg::hamtaAllaLan(),
                                        skriv_diagramfil = TRUE,
                                        diag_lan = TRUE,
                                        diag_kommun = TRUE,
                                        returnera_data = FALSE,
                                        returnera_figur = TRUE,
                                        diag_fargvekt = rddiagram::diagramfarger("rus_sex"),
                                        diag_fargvekt_fokus = rddiagram::diagramfarger("rus_tre_fokus"),
                                        jmf = c("00", "20"),
                                        lan_kommun = "20",
                                        fokus_region = "20",
                                        ggobjektfilnamn_utan_tid = TRUE,
                                        data_namm_lan = "konsumtionskompassen_lan_df",
                                        data_namm_kommun = "konsumtionskompassen_kommun_df") {
  
  utmapp <- intern_sakerstall_utmapp(utmapp, skriv_diagramfil)
  gg_list <- list()
  
  if (length(jmf) > length(diag_fargvekt)) {
    stop("`jmf` innehåller fler regioner (", length(jmf), ") än det finns färger i `diag_fargvekt` (",
         length(diag_fargvekt), ").", call. = FALSE)
  }
  
  diagram_capt <- paste0("Källa: https://www.konsumtionskompassen.se (Stockholm Environment Institute (SEI), 2025)\n",
                         "Bearbetning: Samhällsanalys, Region Dalarna\n",
                         "Diagramförklaring: kg koldioxidekvivalenter per person. För en mer ingående förklaring av hur data har beräknats,\n",
                         "se https://www.konsumtionskompassen.se")
  
  # ========================================== Läser in data ============================================
  # Hela tabellen hämtas en gång och filtreras sedan för respektive diagram
  konsumtionskompassen_alla_df <- rdpostgres::oppnadata_hamta("sei.konsumtionskompassen") |>
    dplyr::filter(!is.na(kg_co2e_per_capita)) |>
    dplyr::mutate(region_namn = rdverktyg::skapa_kortnamn_lan(region_namn, byt_ut_riket_mot_sverige = TRUE)) |>
    dplyr::rename(varde = kg_co2e_per_capita)
  
  if (nrow(konsumtionskompassen_alla_df) == 0) {
    stop("Tabellen sei.konsumtionskompassen i databasen är tom.", call. = FALSE)
  }
  
  # Jämförelse senaste år med fokusregion (1) och Sverige (2) markerade
  skapa_jmf_diagram <- function(df, fokus_namn, diagram_titel, diagramfilnamn) {
    rddiagram::SkapaStapelDiagram(
      skickad_df = df |>
        dplyr::mutate(fokus = dplyr::case_when(region_namn == fokus_namn ~ 1,
                                               region_namn == "Sverige" ~ 2,
                                               TRUE ~ 0)),
      skickad_x_var = "region_namn",
      skickad_y_var = "varde",
      diagram_titel = diagram_titel,
      x_var_fokus = "fokus",
      manual_x_axis_text_vjust = 1,
      manual_x_axis_text_hjust = 1,
      output_mapp = utmapp,
      filnamn_diagram = diagramfilnamn,
      x_axis_sort_value = TRUE,
      diagram_capt = diagram_capt,
      x_axis_lutning = 45,
      manual_y_axis_title = "kg koldioxidekvivalenter per person",
      manual_color = diag_fargvekt_fokus,
      skriv_till_diagramfil = skriv_diagramfil)
  }
  
  # ========================================== Län ============================================
  if (diag_lan == TRUE) {
    
    konsumtionskompassen_df <- konsumtionskompassen_alla_df
    if (!"*" %in% region_vekt) {
      konsumtionskompassen_df <- konsumtionskompassen_df |>
        dplyr::filter(regionkod %in% region_vekt)
    }
    
    if (nrow(konsumtionskompassen_df) == 0) {
      stop("Ingen data i sei.konsumtionskompassen för region_vekt.", call. = FALSE)
    }
    
    if (returnera_data == TRUE) {
      assign(data_namm_lan, konsumtionskompassen_df, envir = .GlobalEnv)
    }
    
    fokus_namn <- rdverktyg::skapa_kortnamn_lan(rdverktyg::hamtaregion_kod_namn(fokus_region)$region,
                                                byt_ut_riket_mot_sverige = TRUE)
    
    # Jämför län senaste år
    senaste_ar <- max(konsumtionskompassen_df$ar)
    diagramfilnamn <- paste0("kons_utslapp_lan_ar_", senaste_ar, ".png")
    
    gg_obj <- skapa_jmf_diagram(
      df = konsumtionskompassen_df |> dplyr::filter(ar == senaste_ar),
      fokus_namn = fokus_namn,
      diagram_titel = paste0("Hushållens totala utsläpp år ", senaste_ar),
      diagramfilnamn = diagramfilnamn)
    
    gg_list <- c(gg_list, list(gg_obj))
    names(gg_list)[[length(gg_list)]] <- diagramfilnamn |> stringr::str_remove(".png")
    
    # Tidsserie där valda regioner jämförs, index (första år = 100)
    tidsserie_df <- konsumtionskompassen_alla_df |>
      dplyr::filter(regionkod %in% jmf) |>
      dplyr::group_by(region_namn) |>
      dplyr::mutate(index = varde / varde[ar == min(ar)] * 100) |>
      dplyr::ungroup()
    
    if (nrow(tidsserie_df) == 0) {
      warning("Ingen data i sei.konsumtionskompassen för jmf - tidsserien skapas inte.", call. = FALSE)
    } else {
      
      forsta_ar <- min(tidsserie_df$ar)
      sista_ar <- max(tidsserie_df$ar)
      diagramfilnamn <- paste0("kons_utslapp_tid_ar_", forsta_ar, "_", sista_ar, ".png")
      
      # y-axelns tak: minst 120, annars närmaste 20-tal över högsta indexvärdet
      y_tak <- max(120, ceiling(max(tidsserie_df$index, na.rm = TRUE) / 20) * 20)
      
      gg_obj <- ggplot2::ggplot(tidsserie_df, ggplot2::aes(x = ar, y = index, color = region_namn, group = region_namn)) +
        ggplot2::geom_line(linewidth = 1.2) +
        ggplot2::geom_point(size = 2.5) +
        ggplot2::scale_color_manual(values = diag_fargvekt) +
        ggplot2::scale_x_continuous(
          breaks = sort(unique(tidsserie_df$ar)),
          expand = ggplot2::expansion(mult = 0.01)) +
        ggplot2::scale_y_continuous(
          limits = c(0, y_tak),
          breaks = seq(0, y_tak, 20),
          minor_breaks = seq(0, y_tak, 5),
          expand = c(0, 0)) +
        ggplot2::labs(
          title = paste0("Förändring i hushållens totala utsläpp ", forsta_ar, "-", sista_ar),
          x = NULL,
          y = "Index (startvärde 100)",
          color = NULL,
          caption = diagram_capt) +
        ggplot2::theme_minimal(base_size = 13) +
        ggplot2::theme(
          plot.title = ggplot2::element_text(hjust = 0.5, size = 18),
          legend.position = "bottom",
          plot.caption = ggplot2::element_text(hjust = 0, face = "italic", size = 11),
          plot.caption.position = "plot",
          panel.grid.major = ggplot2::element_line(color = "grey60", linewidth = 0.4),
          panel.grid.minor.y = ggplot2::element_line(color = "grey85", linewidth = 0.3),
          panel.grid.minor.x = ggplot2::element_blank(),
          panel.grid.major.x = ggplot2::element_blank(),
          axis.text.x = ggplot2::element_text(angle = 0, hjust = 0.5, vjust = 1),
          plot.margin = ggplot2::margin(t = 10, r = 15, b = 10, l = 10))
      
      if (skriv_diagramfil == TRUE) {
        ggplot2::ggsave(filename = file.path(utmapp, diagramfilnamn),
                        plot = gg_obj,
                        width = 12,
                        height = 7,
                        dpi = 300)
      }
      
      gg_list <- c(gg_list, list(gg_obj))
      names(gg_list)[[length(gg_list)]] <- diagramfilnamn |> stringr::str_remove(".png")
    }
  }
  
  # ========================================== Kommun ============================================
  if (diag_kommun == TRUE) {
    
    # Länets kommuner samt länet och riket (som markeras i diagrammet)
    konsumtionskompassen_kommun_df <- konsumtionskompassen_alla_df |>
      dplyr::filter(regionkod %in% rdverktyg::hamtakommuner(lan_kommun, tamedlan = TRUE, tamedriket = TRUE))
    
    if (nrow(konsumtionskompassen_kommun_df) == 0) {
      stop("Ingen kommundata i sei.konsumtionskompassen för lan_kommun = \"", lan_kommun, "\".", call. = FALSE)
    }
    
    if (returnera_data == TRUE) {
      assign(data_namm_kommun, konsumtionskompassen_kommun_df, envir = .GlobalEnv)
    }
    
    lan_namn <- rdverktyg::skapa_kortnamn_lan(rdverktyg::hamtaregion_kod_namn(lan_kommun)$region,
                                              byt_ut_riket_mot_sverige = TRUE)
    
    senaste_ar_kommun <- max(konsumtionskompassen_kommun_df$ar)
    diagramfilnamn <- paste0("kons_utslapp_", lan_namn, "_ar_", senaste_ar_kommun, ".png")
    
    gg_obj <- skapa_jmf_diagram(
      df = konsumtionskompassen_kommun_df |> dplyr::filter(ar == senaste_ar_kommun),
      fokus_namn = lan_namn,
      diagram_titel = paste0("Hushållens totala utsläpp år ", senaste_ar_kommun),
      diagramfilnamn = diagramfilnamn)
    
    gg_list <- c(gg_list, list(gg_obj))
    names(gg_list)[[length(gg_list)]] <- diagramfilnamn |> stringr::str_remove(".png")
  }
  
  # Ta bort tidsbestämningen (t.ex. "_ar_2022" eller "_ar_2015_2022") ur objektnamnen, för t.ex. R-markdownrapporter
  if (ggobjektfilnamn_utan_tid == TRUE && length(gg_list) > 0) {
    names(gg_list) <- stringr::str_remove(names(gg_list), "_ar_\\d{4}(_\\d{4})?$")
  }
  
  if (returnera_figur == TRUE) return(gg_list)
}