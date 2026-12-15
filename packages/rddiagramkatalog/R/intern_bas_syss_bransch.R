# Gemensam logik för diag_bas_syss_per_bransch_manad_jmfr_1ar_tillbaka_scb() och
# diag_bas_syss_per_bransch_kvartal_jmfr_1ar_tillbaka_scb(): efter att funktionerna hämtat sin tabell
# (månads- respektive kvartalstabellen, som har samma struktur) beräknas förändringen mellan två
# perioder per bransch, branscherna sorteras och diagrammet ritas.

# Kontrollerar kon_klartext (anropas före datahämtningen så att felet kommer direkt).
#' @noRd
intern_bas_syss_kontrollera_kon <- function(kon_klartext) {
  if (!all(kon_klartext %in% c("kvinnor", "män", "totalt"))) {
    stop("kon_klartext måste vara en delmängd av c(\"kvinnor\", \"män\", \"totalt\").", call. = FALSE)
  }
  invisible(TRUE)
}

# Sorteringsordning för branscherna, som nivåer i en faktor. I ett liggande diagram ligger den
# första nivån nederst, så "fallande" (största förändringen överst) ger stigande nivåer och tvärtom.
# Sorteringen görs på branschens totala förändring över de grupper som visas (summerade värden, inte
# ett medelvärde av procenttal), så att alla paneler får samma ordning.
#' @noRd
intern_bas_syss_bransch_nivaer <- function(chart_df, tid_nu, tid_da, forandring, sortera_bransch) {
  poang <- chart_df |>
    dplyr::group_by(.data$Bransch) |>
    dplyr::summarise(
      nu = sum(.data[[tid_nu]], na.rm = TRUE),
      da = sum(.data[[tid_da]], na.rm = TRUE),
      .groups = "drop"
    ) |>
    dplyr::mutate(
      poang = if (forandring == "procent") ifelse(.data$da == 0, NA_real_, (.data$nu - .data$da) / .data$da) else .data$nu - .data$da
    )
  # bransch utan värde (NA) hamnar sist, dvs. längst ned
  ordning <- if (sortera_bransch == "fallande") {
    order(poang$poang, poang$Bransch, na.last = FALSE)
  } else {
    order(-poang$poang, poang$Bransch, na.last = FALSE)
  }
  poang$Bransch[ordning]
}

# bas_df: långt format med kolumnerna regionkod, region, `näringsgren SNI 2007`, sni2007kod, kön,
# födelseregion, tid (periodkod, t.ex. "2026M09" eller "2026K3") och varde.
# nu/da: listor med kod (tid), titel (text i diagramtiteln) och fil (text i filnamnet) för
# den senaste respektive den jämförda perioden.
#' @noRd
intern_bas_syss_bransch_jmfr <- function(bas_df, nu, da, dela_upp_pa, kon_klartext, forandring,
                                         sortera_bransch, dagbefolkning, diagram_capt, utmapp,
                                         diag_fargvekt, visa_logga_i_diagram, logga_sokvag,
                                         returnera_data, stodlinjer_avrunda_fem, skriv_diagramfil,
                                         ta_bort_diagramtitel, visa_dataetiketter) {

  dela_kon <- dela_upp_pa %in% c("kön och bakgrund", "kön")
  dela_bakgrund <- dela_upp_pa %in% c("kön och bakgrund", "bakgrund")
  # utan uppdelning på kön visas totalen för kön
  if (!dela_kon) kon_klartext <- "totalt"

  # om ingen färgvektor är medskickad väljs en utifrån kon_klartext: rus_sex om bara totalt visas (då
  # passar inte tvåfärgspaletten "kon"), kon_och_total om alla tre visas, annars "kon" (standardfallet
  # kvinnor+män)
  if (all(is.na(diag_fargvekt))) {
    diag_fargvekt <- if (setequal(kon_klartext, "totalt")) {
      rddiagram::diagramfarger("rus_sex")[if (dela_bakgrund) 1:2 else 1]
    } else if (setequal(kon_klartext, c("kvinnor", "män", "totalt"))) {
      rddiagram::diagramfarger("kon_och_total")
    } else {
      rddiagram::diagramfarger("kon")
    }
  }

  # hämta branschnyckel från Region Dalarnas github-repo depot
  nyckel_bransch <- intern_hamta_branschnyckel()

  chart_df <- bas_df |>
    tidyr::pivot_wider(names_from = tid, values_from = varde) |>
    dplyr::mutate(diff = .data[[nu$kod]] - .data[[da$kod]]) |>
    dplyr::filter(kön %in% kon_klartext,
           `näringsgren SNI 2007` != "Total",
           if (dela_bakgrund) födelseregion != "totalt" else födelseregion == "totalt") |>
    dplyr::left_join(dplyr::select(nyckel_bransch, Br15kod, Bransch), by = c("sni2007kod" = "Br15kod")) |>
    dplyr::mutate(Bransch = ifelse(is.na(Bransch), stringr::str_to_sentence(`näringsgren SNI 2007`), Bransch))

  # procentuell förändring mot den jämförda perioden; NA om utgångsvärdet är 0 eller saknas
  if (forandring == "procent") {
    chart_df <- dplyr::mutate(
      chart_df,
      diff_procent = ifelse(.data[[da$kod]] %in% c(0, NA), NA_real_, .data$diff / .data[[da$kod]] * 100)
    )
  }
  y_var <- if (forandring == "procent") "diff_procent" else "diff"

  # sortering av branscherna (annars den ordning diagrammet själv ger, alfabetisk)
  if (sortera_bransch != "ingen") {
    nivaer <- intern_bas_syss_bransch_nivaer(chart_df, nu$kod, da$kod, forandring, sortera_bransch)
    chart_df$Bransch <- factor(chart_df$Bransch, levels = nivaer)
  }

  # returnera datasetet till global environment, bl.a. bra när man skapar Rmarkdown-rapporter
  if (isTRUE(returnera_data)) {
    assign("chart_df", chart_df, envir = .GlobalEnv)
  }

  # om regioner är alla kommuner i ett län eller alla län i Sverige görs revidering, annars inte
  region_start <- rdverktyg::list_komma_och(rdverktyg::skapa_kortnamn_lan(unique(bas_df$region)))
  region_txt <- rdverktyg::ar_alla_kommuner_i_ett_lan(unique(bas_df$regionkod), returnera_text = TRUE, returtext = region_start)
  region_txt <- rdverktyg::ar_alla_lan_i_sverige(unique(bas_df$regionkod), returnera_text = TRUE, returtext = region_txt)
  regionfil_txt <- region_txt
  region_txt <- paste0(" i ", region_txt)

  # ändra diagramtitel baserat på om det är dag- eller nattbefolkning
  region_txt <- if (dagbefolkning) {
    region_ny <- stringr::str_replace(region_txt, " i ", " på ")
    region_ny <- glue::glue("{region_ny}s arbetsmarknad")
  } else {
    region_ny <- glue::glue(" och boende{region_txt}")
  }

  # ändra diagramfilnamn baserat på om det är dag- eller nattbefolkning
  dagnatt_filnamn <- if (dagbefolkning) "dagbef" else "nattbef"

  titel_start <- if (forandring == "procent") "Procentuell förändring i antal sysselsatta" else "Skillnad i antal sysselsatta"
  diagramtitel <- glue::glue("{titel_start} 15-74 år {region_txt} i {nu$titel} jämfört med {da$titel}")
  # filnamnet får en extra kon_klartext-markör bara om urvalet avviker från standarden (kvinnor+män), så
  # att befintliga filnamn inte påverkas av den nya parametern
  kon_filnamn <- if (!dela_kon || setequal(kon_klartext, c("kvinnor", "män"))) "" else paste0("_", paste(sort(kon_klartext), collapse = "_"))
  # uppdelning som avviker från standarden (kön och bakgrund) märks i filnamnet
  kon_filnamn <- paste0(kon_filnamn, switch(dela_upp_pa, "kön och bakgrund" = "", "kön" = "_kon", "bakgrund" = "_bakgrund", "ingen" = "_totalt"))
  # procent och sortering märks i filnamnet så att diagramfiler inte skriver över varandra
  kon_filnamn <- paste0(kon_filnamn,
                        if (forandring == "procent") "_procent" else "",
                        switch(sortera_bransch, "ingen" = "", "fallande" = "_sortfall", "stigande" = "_sortstig"))
  diagramfil <- glue::glue("bas_syss_{regionfil_txt}_{nu$fil}_jmfrt_med_{da$fil}_{dagnatt_filnamn}{kon_filnamn}.png")

  gg_obj <- rddiagram::SkapaStapelDiagram(
    skickad_df = chart_df,
    skickad_x_var = "Bransch",
    skickad_y_var = y_var,
    skickad_x_grupp = if (dela_kon) "kön" else if (dela_bakgrund) "födelseregion" else NULL,
    diagram_titel = if (ta_bort_diagramtitel) NULL else diagramtitel,
    diagram_capt = diagram_capt,
    diagram_liggande = TRUE,
    stodlinjer_avrunda_fem = stodlinjer_avrunda_fem,
    filnamn_diagram = diagramfil,
    dataetiketter = visa_dataetiketter,
    manual_y_axis_title = if (forandring == "procent") "procent" else "",
    x_axis_lutning = 0,
    manual_color = diag_fargvekt,
    output_mapp = utmapp,
    lagg_pa_logga = visa_logga_i_diagram,
    logga_path = logga_sokvag,
    skriv_till_diagramfil = skriv_diagramfil,
    facet_grp = if (dela_kon && dela_bakgrund) "födelseregion" else NULL,
    facet_scale = "fixed",
    facet_legend_bottom = TRUE
  )

  gg_list <- list(gg_obj)
  names(gg_list) <- stringr::str_remove(diagramfil, ".png")
  gg_list
}
