#' Diagram: varsel per län och näringsgren (Arbetsförmedlingen)
#'
#' Fem diagram över antal personer berörda av varsel om uppsägning, från Arbetsförmedlingens
#' Statistikverktyg. Vilka diagram som skapas väljs med `diagram`:
#' \itemize{
#'   \item `"lan_manad"`: länsjämförelse för en månad (senaste som standard), summerat över alla näringsgrenar.
#'   \item `"lan_12manader"`: länsjämförelse för de senaste tolv månaderna, summerat över alla näringsgrenar.
#'   \item `"tidsserie"`: månadsvis tidsserie för vald region, summerat över alla näringsgrenar.
#'   \item `"bransch_manad"`: vald region fördelad på alla näringsgrenar för en månad.
#'   \item `"bransch_12manader"`: vald region fördelad på alla näringsgrenar för de senaste tolv månaderna.
#' }
#' Varsel räknas i det län där arbetsgivaren har sitt huvudkontor, inte där de berörda arbetar.
#'
#' Datat hämtas med [rdhamtadata::hamta_varsel_lan_af()], som kräver webbläsaren Edge eller Chrome och
#' paketen skrapa och selenider, eller en nedladdad CSV-fil (`fil`). Första anropet i en session
#' tar en stund.
#'
#' **Näringsgrenar och SNI:** SNI 2025 infördes i januari 2026 och bokstavskoderna betyder delvis andra
#' näringsgrenar än i SNI 2007. Näringsgrensdiagrammen för tolv månader använder därför bara de månader
#' som har samma indelning som den senaste månaden (från januari 2026 tills tolv månader med den nya
#' indelningen finns), och källtexten anger hur många månader som ingår. Totalerna per län påverkas inte.
#'
#' @param diagram Vilka diagram som ska skapas, en eller flera av `"lan_manad"`, `"lan_12manader"`,
#'   `"tidsserie"`, `"bransch_manad"` och `"bransch_12manader"`. Standard är alla.
#' @param region_vekt Län (tvåsiffrig länskod, t.ex. `"20"` för Dalarna) eller `"00"` för riket. I
#'   länsjämförelserna markeras valda län; tidsserien och näringsgrensdiagrammen skapas ett per region.
#' @param tid_koder Månad som diagrammen gäller (för tolvmånadersdiagrammen den sista månaden). `"9999"` =
#'   senaste månaden, annars `"2026-05"` eller `"202605"`.
#' @param tidsserie_fran Första månaden i tidsserien, t.ex. `"2010-01"` (standard; är den tidigare än första månaden i datat
#'   börjar serien där). Etikett på x-axeln visas var tolfte månad, så börja gärna i januari.
#' @param fil Sökväg till en CSV-fil som laddats ner ur Statistikverktyget. `NULL` = hämta automatiskt.
#' @param diagram_capt Källtext under diagrammen. `NULL` = standardtext.
#' @param utmapp Mapp där diagram sparas. Måste finnas om `skriv_diagramfil = TRUE`.
#' @param diag_fargvekt Färger: två färger (övriga län, valt län) i länsjämförelserna och en färg för
#'   övriga diagram. `NULL` = paketets standardfärger.
#' @param visa_logga_i_diagram TRUE om loggan ska visas i diagrammen.
#' @param logga_sokvag Sökväg till logga.
#' @param visa_dataetiketter Visa antal som etiketter vid staplarna (stapeldiagrammen).
#' @param stodlinjer_avrunda_fem Avrunda stödlinjerna till närmaste femtal.
#' @param skriv_diagramfil TRUE om diagrammen ska skrivas till fil.
#' @param returnera_data Skall data läggas i R-studios globala miljö (som `varsel_df`).
#' @param returnera_figur Skall en lista med figurer returneras.
#'
#' @return En namngiven lista med `ggplot`-objekt.
#' @export
diag_varsel_lan_af <- function(
    diagram = c("lan_manad", "lan_12manader", "tidsserie", "bransch_manad", "bransch_12manader"),
    region_vekt = "20",
    tid_koder = "9999",
    tidsserie_fran = "2010-01",
    fil = NULL,
    diagram_capt = NULL,
    utmapp = rdverktyg::utskriftsmapp(),
    diag_fargvekt = NULL,
    visa_logga_i_diagram = TRUE,
    logga_sokvag = NA,
    visa_dataetiketter = TRUE,
    stodlinjer_avrunda_fem = TRUE,
    skriv_diagramfil = TRUE,
    returnera_data = FALSE,
    returnera_figur = TRUE) {

  diagram <- match.arg(diagram, several.ok = TRUE)
  utmapp <- intern_sakerstall_utmapp(utmapp, skriv_diagramfil)
  region_vekt <- unique(sprintf("%02d", as.integer(region_vekt)))

  varsel <- rdhamtadata::hamta_varsel_lan_af(fil = fil)
  if (isTRUE(returnera_data)) assign("varsel_df", varsel, envir = .GlobalEnv)

  manader <- sort(unique(varsel$manad))
  senaste <- intern_varsel_tolka_manad(tid_koder, manader)
  fonster12 <- manader[manader <= senaste & manader > seq(senaste, by = "-12 months", length.out = 2)[2]]

  regioner <- varsel |>
    dplyr::distinct(regionkod, region)
  okanda <- setdiff(region_vekt, regioner$regionkod)
  if (length(okanda) > 0) {
    stop("Okänd regionkod i `region_vekt`: ", paste(okanda, collapse = ", "),
         ". Giltiga är tvåsiffriga länskoder och \"00\" (riket).", call. = FALSE)
  }
  kortnamn <- function(kod) {
    rdverktyg::skapa_kortnamn_lan(regioner$region[regioner$regionkod == kod][1])
  }

  kalla_txt <- "Källa: Arbetsförmedlingen (Statistikverktyget, varsel). Bearbetning: Samhällsanalys, Region Dalarna."
  capt <- function(extra) paste0(diagram_capt %||% kalla_txt, "\n", extra)
  huvudkontor_txt <- "Varsel räknas i det län där arbetsgivaren har sitt huvudkontor."

  gg_list <- list()
  lagg_till <- function(gg, namn) {
    gg_list[[namn]] <<- gg
    invisible(NULL)
  }

  # ================================================ Länsjämförelser ==========================================
  if (any(c("lan_manad", "lan_12manader") %in% diagram)) {
    lan_df <- varsel |>
      dplyr::filter(!regionkod %in% c("00", "99")) |>
      dplyr::group_by(regionkod, region, manad) |>
      dplyr::summarise(antal = sum(antal, na.rm = TRUE), .groups = "drop")

    skapa_lan <- function(manader_valda, titel, extra_capt, filnamn_del) {
      df <- lan_df |>
        dplyr::filter(manad %in% manader_valda) |>
        dplyr::group_by(regionkod, region) |>
        dplyr::summarise(antal = sum(antal), .groups = "drop") |>
        dplyr::mutate(
          lan = rdverktyg::skapa_kortnamn_lan(region),
          markering = factor(ifelse(regionkod %in% region_vekt, "Valt län", "Övriga län"),
                             levels = c("Övriga län", "Valt län"))
        )
      farger <- diag_fargvekt %||% c(rddiagram::diagramfarger("rd_gra")[1], rddiagram::diagramfarger("rd_gron")[1])
      filnamn <- paste0("varsel_lan_", filnamn_del, ".png")
      gg <- rddiagram::SkapaStapelDiagram(
        skickad_df = df,
        skickad_x_var = "lan",
        skickad_y_var = "antal",
        skickad_x_grupp = "markering",
        x_axis_sort_value = TRUE,
        diagram_liggande = TRUE,
        diagram_titel = titel,
        diagram_capt = capt(extra_capt),
        dataetiketter = visa_dataetiketter,
        dataetikett_storlek = 3,
        legend_tabort = TRUE,
        manual_color = farger,
        manual_y_axis_title = "",
        x_axis_lutning = 0,
        stodlinjer_avrunda_fem = stodlinjer_avrunda_fem,
        output_mapp = utmapp,
        filnamn_diagram = filnamn,
        lagg_pa_logga = visa_logga_i_diagram,
        logga_path = logga_sokvag,
        skriv_till_diagramfil = skriv_diagramfil
      )
      lagg_till(gg, sub("\\.png$", "", filnamn))
    }

    if ("lan_manad" %in% diagram) {
      skapa_lan(
        senaste,
        paste0("Personer berörda av varsel per län i ", intern_varsel_manadtext(senaste)),
        paste0(huvudkontor_txt, " Alla näringsgrenar."),
        format(senaste, "%Y-%m")
      )
    }
    if ("lan_12manader" %in% diagram) {
      skapa_lan(
        fonster12,
        paste0("Personer berörda av varsel per län, tolv månader till och med ", intern_varsel_manadtext(senaste)),
        paste0(huvudkontor_txt, " Alla näringsgrenar, ", intern_varsel_intervalltext(fonster12), "."),
        paste0("12man_", format(senaste, "%Y-%m"))
      )
    }
  }

  # ================================================ Tidsserie ================================================
  if ("tidsserie" %in% diagram) {
    fran <- intern_varsel_tolka_manad(tidsserie_fran, manader, maste_finnas = FALSE)
    for (kod in region_vekt) {
      df <- varsel |>
        dplyr::filter(regionkod == kod, manad >= fran, manad <= senaste) |>
        dplyr::group_by(manad) |>
        dplyr::summarise(antal = sum(antal, na.rm = TRUE), .groups = "drop") |>
        dplyr::arrange(manad) |>
        dplyr::mutate(manad_ar = factor(intern_varsel_manadtext(manad, kort = TRUE),
                                        levels = intern_varsel_manadtext(manad, kort = TRUE)))
      filnamn <- paste0("varsel_tidsserie_", intern_varsel_filnamnsdel(kortnamn(kod)), ".png")
      gg <- rddiagram::SkapaLinjeDiagram(
        skickad_df = df,
        skickad_x_var = "manad_ar",
        skickad_y_var = "antal",
        diagram_titel = paste0("Personer berörda av varsel per månad", intern_varsel_i_region(kod, kortnamn(kod))),
        diagram_capt = capt(paste0(huvudkontor_txt, " Alla näringsgrenar.")),
        manual_color = diag_fargvekt %||% rddiagram::diagramfarger("rd_gron")[1],
        manual_y_axis_title = "",
        x_axis_visa_var_xe_etikett = 12,
        stodlinjer_avrunda_fem = stodlinjer_avrunda_fem,
        output_mapp = utmapp,
        filnamn_diagram = filnamn,
        lagg_pa_logga = visa_logga_i_diagram,
        logga_path = logga_sokvag,
        skriv_till_diagramfil = skriv_diagramfil
      )
      lagg_till(gg, sub("\\.png$", "", filnamn))
    }
  }

  # ================================================ Näringsgrenar ============================================
  if (any(c("bransch_manad", "bransch_12manader") %in% diagram)) {
    sni_senaste <- unique(varsel$sni_version[varsel$manad == senaste])
    for (kod in region_vekt) {
      skapa_bransch <- function(manader_valda, titel, extra_capt, filnamn_del) {
        df <- varsel |>
          dplyr::filter(regionkod == kod, manad %in% manader_valda) |>
          dplyr::group_by(sni_kod, bransch) |>
          dplyr::summarise(antal = sum(antal, na.rm = TRUE), .groups = "drop") |>
          dplyr::mutate(bransch_etikett = stringr::str_wrap(stringr::str_trunc(bransch, 76), 38))
        filnamn <- paste0("varsel_bransch_", intern_varsel_filnamnsdel(kortnamn(kod)), "_", filnamn_del, ".png")
        gg <- rddiagram::SkapaStapelDiagram(
          skickad_df = df,
          skickad_x_var = "bransch_etikett",
          skickad_y_var = "antal",
          x_axis_sort_value = TRUE,
          diagram_liggande = TRUE,
          diagram_titel = paste0(titel, intern_varsel_i_region(kod, kortnamn(kod))),
          diagram_capt = capt(extra_capt),
          dataetiketter = visa_dataetiketter,
          dataetikett_storlek = 3,
          manual_color = diag_fargvekt %||% rddiagram::diagramfarger("rd_gron")[1],
          manual_y_axis_title = "",
          x_axis_lutning = 0,
          x_axis_storlek = 9,
          diagramfil_hojd = 10,
          stodlinjer_avrunda_fem = stodlinjer_avrunda_fem,
          output_mapp = utmapp,
          filnamn_diagram = filnamn,
          lagg_pa_logga = visa_logga_i_diagram,
          logga_path = logga_sokvag,
          skriv_till_diagramfil = skriv_diagramfil
        )
        lagg_till(gg, sub("\\.png$", "", filnamn))
      }

      if ("bransch_manad" %in% diagram) {
        skapa_bransch(
          senaste,
          paste0("Personer berörda av varsel per näringsgren, ", intern_varsel_manadtext(senaste)),
          paste0(huvudkontor_txt, " Näringsgrenar enligt ", sni_senaste, "."),
          format(senaste, "%Y-%m")
        )
      }
      if ("bransch_12manader" %in% diagram) {
        # bara månader med samma indelning som den senaste (annars betyder bokstäverna olika saker)
        samma_sni <- manader[varsel$sni_version[match(manader, varsel$manad)] == sni_senaste]
        manader_bransch <- intersect(fonster12, samma_sni)
        extra <- if (length(manader_bransch) < length(fonster12)) {
          paste0(" Endast ", length(manader_bransch), " månader (", intern_varsel_intervalltext(manader_bransch),
                 ") eftersom näringsgrensindelningen byttes till ", sni_senaste, ".")
        } else {
          paste0(" ", intern_varsel_intervalltext(manader_bransch), ".")
        }
        skapa_bransch(
          manader_bransch,
          paste0("Personer berörda av varsel per näringsgren, ", length(manader_bransch), " månader till och med ",
                 intern_varsel_manadtext(senaste)),
          paste0(huvudkontor_txt, extra),
          paste0("12man_", format(senaste, "%Y-%m"))
        )
      }
    }
  }

  if (isTRUE(returnera_figur)) return(gg_list)
  invisible(NULL)
}
