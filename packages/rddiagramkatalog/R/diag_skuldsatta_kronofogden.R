#' Diagram: skuldsatta hos Kronofogden (Kronofogden och SCB)
#'
#' Upp till tre stapeldiagram per kön för valt län: antal personer med
#' skulder under indrivning hos Kronofogden per år, antal långsiktigt
#' skuldsatta (i Kronofogdens register i mer än 20 år) per år, samt andelen
#' av befolkningen med skulder hos Kronofogden per åldersgrupp senaste år.
#' Data laddas automatiskt ned från Kronofogdens öppna data (entryscape) och,
#' för befolkningen, från SCB:s öppna statistikdatabas (TAB5557). Datasetet
#' med skuldsatta laddas bara ned en gång även om båda diagrammen som bygger
#' på det skapas.
#'
#' @param utmapp Mapp där figuren sparas. Måste finnas om
#'   `skriv_diagramfil = TRUE`.
#' @param region_vekt Vilket län (länskod, två siffror) som ska väljas. Ett
#'   län åt gången.
#' @param skriv_diagramfil Skall figurerna sparas.
#' @param diag_langsiktiga_skulder Skapa diagram: antal långsiktigt
#'   skuldsatta (mer än 20 år) per år.
#' @param diag_skulder Skapa diagram: antal skuldsatta per år.
#' @param diag_andel_skuldsatta Skapa diagram: andel av befolkningen med
#'   skulder per åldersgrupp senaste år.
#' @param returnera_data Skall data läggas i R-studios globala miljö.
#' @param returnera_figur Skall en lista med figurer returneras.
#' @param diag_fargvekt Vilka färger som ska användas i diagrammen (en per
#'   kön).
#' @param data_namm_langsiktiga Namn på dataobjektet för långsiktigt
#'   skuldsatta som läggs i globala miljön om `returnera_data = TRUE`.
#' @param data_namm_skulder Namn på dataobjektet för skuldsatta som läggs i
#'   globala miljön om `returnera_data = TRUE`.
#' @param data_namm_andel Namn på dataobjektet för andel skuldsatta som läggs
#'   i globala miljön om `returnera_data = TRUE`.
#'
#' @return En namngiven lista med `ggplot`-objekt.
#' @export
diag_skuldsatta_kronofogden <- function(utmapp = rdverktyg::utskriftsmapp(),
                                        region_vekt = "20",
                                        skriv_diagramfil = TRUE,
                                        diag_langsiktiga_skulder = TRUE,
                                        diag_skulder = TRUE,
                                        diag_andel_skuldsatta = TRUE,
                                        returnera_data = FALSE,
                                        returnera_figur = TRUE,
                                        diag_fargvekt = rddiagram::diagramfarger("kon"),
                                        data_namm_langsiktiga = "langsiktiga_skulder_df_sum",
                                        data_namm_skulder = "skulder_df_sum",
                                        data_namm_andel = "skulder_andel_df") {

  utmapp <- intern_sakerstall_utmapp(utmapp, skriv_diagramfil)
  gg_list <- list()

  if (length(region_vekt) != 1 || nchar(region_vekt) != 2 || region_vekt == "00") {
    stop("`region_vekt` ska vara en länskod (två siffror, ej riket), ett län åt gången.", call. = FALSE)
  }

  # Kronofogdens data saknar regionkoder - länen anges med kortnamn i versaler (t.ex. "DALARNA")
  vald_region <- rdverktyg::skapa_kortnamn_lan(rdverktyg::hamtaregion_kod_namn(region_vekt)$region)
  valt_lan <- stringr::str_to_upper(vald_region, locale = "sv")

  # Laddar ned ett dataset från Kronofogden, med tydligt felmeddelande om det inte går
  hamta_kronofogden <- function(url) {
    tryCatch(
      rdverktyg::hamta_excel_dataset_med_url(url),
      error = function(e) {
        stop("Kunde inte ladda ned data från Kronofogden:\n", url, "\n",
             "Kronofogden kan begränsa hur ofta samma dataset får laddas ned - vänta en stund och försök igen.\n",
             "Ursprungligt fel: ", conditionMessage(e), call. = FALSE)
      }) |>
      dplyr::select(-dplyr::any_of("kolumnnamn")) |>
      dplyr::mutate(År = as.character(År),
                    Kön = dplyr::case_when(Kön == "Kvinna" ~ "kvinnor",
                                           Kön == "Man" ~ "män",
                                           TRUE ~ Kön)) |>
      dplyr::filter(Kön %in% c("kvinnor", "män"))
  }

  # Filtrerar på valt län och stoppar med tydligt meddelande om inget finns
  filtrera_lan <- function(df) {
    lan_i_data <- sort(unique(df$Län))
    df <- df |> dplyr::filter(Län == valt_lan)
    if (nrow(df) == 0) {
      stop("Ingen data från Kronofogden för \"", valt_lan, "\". Länsnamnen i data är: ",
           paste(lan_i_data, collapse = ", "), call. = FALSE)
    }
    df
  }

  # Stapeldiagram med kön som grupp
  skapa_diagram <- function(df, x_var, y_var, diagramtitel, diagram_capt, y_titel, diagramfilnamn) {
    rddiagram::SkapaStapelDiagram(
      skickad_df = df,
      skickad_x_var = x_var,
      skickad_y_var = y_var,
      skickad_x_grupp = "Kön",
      x_axis_lutning = 0,
      manual_color = diag_fargvekt,
      diagram_titel = diagramtitel,
      diagram_capt = diagram_capt,
      stodlinjer_avrunda_fem = TRUE,
      manual_y_axis_title = y_titel,
      output_mapp = utmapp,
      filnamn_diagram = diagramfilnamn,
      skriv_till_diagramfil = skriv_diagramfil)
  }

  # ========================================== Långsiktigt skuldsatta ============================================
  if (diag_langsiktiga_skulder == TRUE) {

    # Skuldsatta mer än 20 år: https://kronofogden.entryscape.net/catalog/2/datasets/196
    langsiktiga_skulder_df_sum <- hamta_kronofogden("https://kronofogden.entryscape.net/store/2/resource/199") |>
      filtrera_lan() |>
      dplyr::group_by(År, Län, Kön) |>
      dplyr::summarise(Antal_skuldsatta = sum(`Antal personer`), .groups = "drop")

    if (returnera_data == TRUE) {
      assign(data_namm_langsiktiga, langsiktiga_skulder_df_sum, envir = .GlobalEnv)
    }

    diagramfilnamn <- paste0("Antal_langsiktigt_skuldsatta_", vald_region, ".png")

    gg_obj <- skapa_diagram(
      df = langsiktiga_skulder_df_sum,
      x_var = "År",
      y_var = "Antal_skuldsatta",
      diagramtitel = paste0("Antal med skulder under minst 20 år till Kronofogden i ", vald_region),
      diagram_capt = paste0("Källa: Kronofogden.\nBearbetning: Samhällsanalys, Region Dalarna.\n",
                            "Diagramförklaring: Skuldsatta personer som funnits i Kronofogdens register i mer än 20 år"),
      y_titel = "Antal långsiktigt skuldsatta",
      diagramfilnamn = diagramfilnamn)

    gg_list <- c(gg_list, list(gg_obj))
    names(gg_list)[[length(gg_list)]] <- diagramfilnamn |> stringr::str_remove(".png")
  }

  # ========================================== Skuldsatta (laddas ned en gång) ============================================
  if (diag_skulder == TRUE || diag_andel_skuldsatta == TRUE) {
    # Personer med skulder under indrivning hos Kronofogden: https://kronofogden.entryscape.net/catalog/2/datasets/3
    skulder_lan_df <- hamta_kronofogden("https://kronofogden.entryscape.net/store/2/resource/25") |>
      filtrera_lan()
  }

  if (diag_skulder == TRUE) {

    skulder_df_sum <- skulder_lan_df |>
      dplyr::group_by(År, Län, Kön) |>
      dplyr::summarise(Antal_skuldsatta = sum(`Antal skuldsatta`),
                       Total_skuld = sum(Skuldbelopp),
                       Skuld_per_person = Total_skuld / Antal_skuldsatta,
                       .groups = "drop")

    if (returnera_data == TRUE) {
      assign(data_namm_skulder, skulder_df_sum, envir = .GlobalEnv)
    }

    diagramfilnamn <- paste0("Antal_skuldsatta_", vald_region, ".png")

    gg_obj <- skapa_diagram(
      df = skulder_df_sum,
      x_var = "År",
      y_var = "Antal_skuldsatta",
      diagramtitel = paste0("Antal med skulder till Kronofogden i ", vald_region),
      diagram_capt = paste0("Källa: Kronofogden.\nBearbetning: Samhällsanalys, Region Dalarna.\n",
                            "Diagramförklaring: Antal personer med skulder under indrivning hos Kronofogden"),
      y_titel = "Antal med skulder hos Kronofogden",
      diagramfilnamn = diagramfilnamn)

    gg_list <- c(gg_list, list(gg_obj))
    names(gg_list)[[length(gg_list)]] <- diagramfilnamn |> stringr::str_remove(".png")
  }

  # ========================================== Andel skuldsatta per åldersgrupp ============================================
  if (diag_andel_skuldsatta == TRUE) {

    # Befolkning per kön och åldersgrupp (samma grupper som i Kronofogdens data)
    befolkning_df <- pxweb2r::pxweb2_get_data(
      table = "TAB5557",
      query = list(
        Region       = region_vekt,
        Civilstand   = "totalt, samtliga civilstånd",
        Alder        = "*",
        Kon          = c("1", "2"),
        ContentsCode = "Folkmängd",
        Tid          = "*"),
      quiet = TRUE) |>
      dplyr::filter(stringr::str_detect(ålder, "^\\d+\\+? år$")) |>   # bara enskilda åldersår: "0 år", "17 år", "100+ år"
      dplyr::mutate(ålder = as.integer(readr::parse_number(ålder)),
                    Ålder = dplyr::case_when(
                      dplyr::between(ålder, 0, 17)  ~ "0-17 år",
                      dplyr::between(ålder, 18, 25) ~ "18-25 år",
                      dplyr::between(ålder, 26, 34) ~ "26-34 år",
                      dplyr::between(ålder, 35, 44) ~ "35-44 år",
                      dplyr::between(ålder, 45, 54) ~ "45-54 år",
                      dplyr::between(ålder, 55, 64) ~ "55-64 år",
                      ålder > 64                    ~ "65+ år")) |>
      dplyr::group_by(Kön = kön, År = år, Ålder) |>
      dplyr::summarise(antal_personer = sum(value), .groups = "drop")

    # Senaste år som finns i både Kronofogdens och SCB:s data
    gemensamma_ar <- intersect(unique(skulder_lan_df$År), unique(befolkning_df$År))
    if (length(gemensamma_ar) == 0) {
      stop("Inget gemensamt år i Kronofogdens och SCB:s data - andelen skuldsatta kan inte beräknas.", call. = FALSE)
    }
    valt_ar <- max(gemensamma_ar)

    skulder_andel_df <- skulder_lan_df |>
      dplyr::filter(År == valt_ar) |>
      dplyr::group_by(År, Ålder, Kön) |>
      dplyr::summarise(Antal_skuldsatta = sum(`Antal skuldsatta`),
                       Total_skuld = sum(Skuldbelopp),
                       Skuld_per_person = Total_skuld / Antal_skuldsatta,
                       .groups = "drop") |>
      dplyr::left_join(befolkning_df, by = c("År", "Ålder", "Kön")) |>
      dplyr::mutate(skulder_andel_proc = (Antal_skuldsatta / antal_personer) * 100)

    # Åldersgrupper i Kronofogdens data som inte matchar SCB:s grupper får ingen andel
    ej_matchade <- unique(skulder_andel_df$Ålder[is.na(skulder_andel_df$antal_personer)])
    if (length(ej_matchade) > 0) {
      warning("Åldersgrupper i Kronofogdens data utan motsvarighet i befolkningsdata (visas inte): ",
              paste(ej_matchade, collapse = ", "), call. = FALSE)
    }

    if (returnera_data == TRUE) {
      assign(data_namm_andel, skulder_andel_df, envir = .GlobalEnv)
    }

    diagramfilnamn <- paste0("Andel_skuldsatta_", vald_region, ".png")

    gg_obj <- skapa_diagram(
      df = skulder_andel_df |> dplyr::filter(!is.na(skulder_andel_proc)),
      x_var = "Ålder",
      y_var = "skulder_andel_proc",
      diagramtitel = paste0("Andel med skulder till Kronofogden i ", vald_region, " år ", valt_ar),
      diagram_capt = paste0("Källa: Kronofogden och SCB.\nBearbetning: Samhällsanalys, Region Dalarna.\n",
                            "Diagramförklaring: Andel av befolkningen i en viss åldersgrupp med skulder under indrivning hos Kronofogden."),
      y_titel = "procent",
      diagramfilnamn = diagramfilnamn)

    gg_list <- c(gg_list, list(gg_obj))
    names(gg_list)[[length(gg_list)]] <- diagramfilnamn |> stringr::str_remove(".png")
  }

  if (returnera_figur == TRUE) return(gg_list)
}
