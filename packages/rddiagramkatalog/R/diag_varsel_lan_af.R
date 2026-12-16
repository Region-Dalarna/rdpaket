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
#' Länsdiagrammen och tidsserien kan visas som antal personer (`matt = "antal"`), som antal per 1 000
#' sysselsatta (`"per_1000"`) eller båda. Nämnaren är SCB:s sysselsatta efter arbetsställets belägenhet
#' (dagbefolkning) per län och år ([rdhamtadata::hamta_sysselsatta_lan_ar_scb()]); för månader i ett år som
#' SCB ännu inte publicerat används det senaste året, och diagrammets text anger vilket år som använts.
#' Serien har ett litet nivåskifte mellan 2019 och 2020 (RAMS respektive BAS). Näringsgrensdiagrammen
#' visas bara som antal, eftersom SCB:s sysselsatta per näringsgren följer en annan SNI-version än varselstatistiken.
#'
#' Datat hämtas med [rdhamtadata::hamta_varsel_lan_af()], som kräver webbläsaren Edge eller Chrome och
#' paketen skrapa och selenider, eller en nedladdad CSV-fil (`fil`). Första anropet i en session
#' tar en stund.
#'
#' **Näringsgrenar och SNI:** SNI 2025 infördes i januari 2026 och bokstavskoderna betyder delvis andra
#' näringsgrenar än i SNI 2007. Med Region Dalarnas branschindelning (`branschindelning = "rd"`) förs
#' båda versionerna till samma 15 branscher. Med Arbetsförmedlingens egen indelning (`"af"`) använder
#' tolvmånadersdiagrammet bara de månader som har samma indelning som den senaste månaden, och källtexten
#' anger hur många månader som ingår. Totalerna per län påverkas inte.
#'
#' @param diagram Vilka diagram som ska skapas, en eller flera av `"lan_manad"`, `"lan_12manader"`,
#'   `"tidsserie"`, `"bransch_manad"` och `"bransch_12manader"`. Standard är alla.
#' @param matt `"antal"` (standard) och/eller `"per_1000"` (antal per 1 000 sysselsatta). Bägge anges som
#'   `c("antal", "per_1000")`. Gäller `"lan_manad"`, `"lan_12manader"` och `"tidsserie"`; näringsgrensdiagrammen
#'   visas alltid som antal.
#' @param region_vekt Län (tvåsiffrig länskod, t.ex. `"20"` för Dalarna) eller `"00"` för riket. I
#'   länsjämförelserna markeras valda län; tidsserien och näringsgrensdiagrammen skapas ett per region.
#' @param tid_koder Månad som diagrammen gäller (för tolvmånadersdiagrammen den sista månaden). `"9999"` =
#'   senaste månaden, annars `"2026-05"` eller `"202605"`.
#' @param tidsserie_fran Första månaden i tidsserien, t.ex. `"2010-01"` (standard; är den tidigare än första månaden i datat
#'   börjar serien där). Etikett på x-axeln visas var tolfte månad, så börja gärna i januari.
#' @param fil Sökväg till en CSV-fil som laddats ner ur Statistikverktyget. `NULL` = hämta automatiskt.
#' @param diagram_capt Källtext under diagrammen. `NULL` = standardtext.
#' @param utmapp Mapp där diagram sparas. Måste finnas om `skriv_diagramfil = TRUE`.
#' @param diag_fargvekt Färger: två färger (övriga län, valt län), eller tre om riket visas (övriga
#'   län, valt län, riket), i länsjämförelserna och en färg för övriga diagram. `NULL` = färgerna som
#'   `farg_lan` anger.
#' @param farg_lan Färgsättning av länsjämförelserna: `"gron"` (standard) har övriga län ljusgröna och
#'   valt län mörkgrönt (`rus_tva_fokus`); `"gra_gron"` har övriga län grå och valt län grönt. Riket (se
#'   `visa_riket`) är alltid svart.
#' @param visa_riket TRUE om riket ska vara med som en egen stapel (svart) i länsjämförelserna. Standard
#'   är `FALSE`, eftersom riket i antal är många gånger större än ett enskilt län; passar främst för
#'   `matt = "per_1000"`.
#' @param branschindelning Näringsgrensdiagrammen: `"rd"` (standard) använder Region Dalarnas
#'   branschindelning och branschnamn, samma som i `diag_bas_syss_per_bransch_manad_jmfr_1ar_tillbaka_scb()`
#'   (15 branscher; SNI 2007 och SNI 2025 översätts till samma grupper, så alla tolv månader kan
#'   användas även över SNI-bytet). `"af"` använder Arbetsförmedlingens egna avdelningar och namn
#'   (med begränsningen av tolvmånadersdiagrammet till månader med samma SNI-version).
#' @param uteslut_branscher_utan_varsel TRUE (standard) tar bort näringsgrenar utan några varsel i
#'   näringsgrensdiagrammen; `FALSE` visar alla näringsgrenar, även med noll.
#' @param uteslut_tomma_diagram TRUE (standard) hoppar över diagram där det inte finns några varsel
#'   (data saknas eller alla värden är noll) och skriver ett meddelande; `FALSE` ritar dem ändå.
#' @param visa_logga_i_diagram TRUE om loggan ska visas i diagrammen.
#' @param logga_sokvag Sökväg till logga.
#' @param visa_dataetiketter Visa antal som etiketter vid staplarna (stapeldiagrammen). Standard är `FALSE`.
#' @param stodlinjer_avrunda_fem Avrunda stödlinjerna till närmaste femtal.
#' @param skriv_diagramfil TRUE om diagrammen ska skrivas till fil.
#' @param returnera_data Skall data läggas i R-studios globala miljö (som `varsel_df`).
#' @param returnera_figur Skall en lista med figurer returneras.
#'
#' @return En namngiven lista med `ggplot`-objekt.
#' @export
diag_varsel_lan_af <- function(
    diagram = c("lan_manad", "lan_12manader", "tidsserie", "bransch_manad", "bransch_12manader"),
    matt = "antal",
    region_vekt = "20",
    tid_koder = "9999",
    tidsserie_fran = "2010-01",
    fil = NULL,
    diagram_capt = NULL,
    utmapp = rdverktyg::utskriftsmapp(),
    diag_fargvekt = NULL,
    farg_lan = c("gron", "gra_gron"),
    visa_riket = FALSE,
    branschindelning = c("rd", "af"),
    uteslut_branscher_utan_varsel = TRUE,
    uteslut_tomma_diagram = TRUE,
    visa_logga_i_diagram = TRUE,
    logga_sokvag = NA,
    visa_dataetiketter = FALSE,
    stodlinjer_avrunda_fem = TRUE,
    skriv_diagramfil = TRUE,
    returnera_data = FALSE,
    returnera_figur = TRUE) {

  diagram <- match.arg(diagram, several.ok = TRUE)
  matt <- match.arg(matt, choices = c("antal", "per_1000"), several.ok = TRUE)
  farg_lan <- match.arg(farg_lan)
  branschindelning <- match.arg(branschindelning)
  utmapp <- intern_sakerstall_utmapp(utmapp, skriv_diagramfil)
  region_vekt <- unique(sprintf("%02d", as.integer(region_vekt)))

  varsel <- rdhamtadata::hamta_varsel_lan_af(fil = fil)
  if (isTRUE(returnera_data)) assign("varsel_df", varsel, envir = .GlobalEnv)

  # nämnare till "per 1 000 sysselsatta" (bara om det efterfrågas och något diagram använder det)
  hoppa_over <- function(df, kolumn, namn) {
    tomt <- isTRUE(uteslut_tomma_diagram) && intern_varsel_ar_tomt(df, kolumn)
    if (tomt) message("Hoppar över ", namn, ": inga varsel i urvalet.")
    tomt
  }
  behover_per_1000 <- "per_1000" %in% matt && any(c("lan_manad", "lan_12manader", "tidsserie") %in% diagram)
  sysselsatta <- if (behover_per_1000) rdhamtadata::hamta_sysselsatta_lan_ar_scb() else NULL
  if ("per_1000" %in% matt && any(c("bransch_manad", "bransch_12manader") %in% diagram)) {
    message("Näringsgrensdiagrammen visas bara som antal (SCB:s sysselsatta per näringsgren följer en annan SNI-version).")
  }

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

  # Nämnare till "per 1 000 sysselsatta": årets sysselsatta, men högst det senaste år SCB publicerat
  nyaste_ss_ar <- if (!is.null(sysselsatta)) max(sysselsatta$ar) else NA_integer_
  ss_ar <- function(manad) pmin(as.integer(format(manad, "%Y")), nyaste_ss_ar)
  per_1000_tillagg <- function(df, ar_per_rad) {
    df |>
      dplyr::mutate(ss_ar = ar_per_rad) |>
      dplyr::left_join(
        dplyr::select(sysselsatta, regionkod, ss_ar = ar, sysselsatta),
        by = c("regionkod", "ss_ar")
      ) |>
      dplyr::mutate(varde = antal / sysselsatta * 1000)
  }
  tagg_per1000 <- function(typ) if (typ == "per_1000") "_per1000" else ""

  # ================================================ Länsjämförelser ==========================================
  if (any(c("lan_manad", "lan_12manader") %in% diagram)) {
    lan_df <- varsel |>
      dplyr::filter(regionkod != "99", visa_riket | regionkod != "00") |>
      dplyr::group_by(regionkod, region, manad) |>
      dplyr::summarise(antal = sum(antal, na.rm = TRUE), .groups = "drop")

    skapa_lan <- function(typ, manader_valda, tid_txt, extra_capt, filnamn_del) {
      df <- lan_df |>
        dplyr::filter(manad %in% manader_valda) |>
        dplyr::group_by(regionkod, region) |>
        dplyr::summarise(antal = sum(antal), .groups = "drop")
      per1000 <- typ == "per_1000"
      if (per1000) {
        df <- per_1000_tillagg(df, ss_ar(senaste))
        titel <- paste0("Personer berörda av varsel per 1 000 sysselsatta och län", tid_txt)
        extra_capt <- paste0("Per 1 000 sysselsatta (SCB, dagbefolkning ", ss_ar(senaste), "). ", extra_capt)
      } else {
        titel <- paste0("Personer berörda av varsel per län", tid_txt)
        df$varde <- df$antal
      }
      df <- df |>
        dplyr::mutate(
          lan = ifelse(regionkod == "00", "Riket", rdverktyg::skapa_kortnamn_lan(region)),
          markering = factor(ifelse(regionkod == "00", "Riket", ifelse(regionkod %in% region_vekt, "Valt län", "Övriga län")),
                             levels = c("Övriga län", "Valt län", if (visa_riket) "Riket"))
        )
      if (hoppa_over(df, "varde", paste0("länsdiagrammet", tid_txt))) return(invisible(NULL))
      farger <- diag_fargvekt %||% if (farg_lan == "gron") {
        rddiagram::diagramfarger("rus_tva_fokus")
      } else {
        c(rddiagram::diagramfarger("rd_gra")[1], rddiagram::diagramfarger("rd_gron")[1])
      }
      # riket är alltid svart
      if (visa_riket && length(farger) == 2) farger <- c(farger, rddiagram::diagramfarger("rus_tre_fokus")[3])
      filnamn <- paste0("varsel_lan_", filnamn_del, tagg_per1000(typ), ".png")
      gg <- rddiagram::SkapaStapelDiagram(
        skickad_df = df,
        skickad_x_var = "lan",
        skickad_y_var = "varde",
        skickad_x_grupp = "markering",
        x_axis_sort_value = TRUE,
        diagram_liggande = TRUE,
        diagram_titel = titel,
        diagram_capt = capt(extra_capt),
        dataetiketter = visa_dataetiketter,
        dataetikett_storlek = 3,
        dataetiketter_antal_dec = if (per1000) 1 else 0,
        legend_tabort = TRUE,
        manual_color = farger,
        manual_y_axis_title = "",
        x_axis_lutning = 0,
        stodlinjer_avrunda_fem = stodlinjer_avrunda_fem && !per1000,
        output_mapp = utmapp,
        filnamn_diagram = filnamn,
        lagg_pa_logga = visa_logga_i_diagram,
        logga_path = logga_sokvag,
        skriv_till_diagramfil = skriv_diagramfil
      )
      lagg_till(gg, sub("\\.png$", "", filnamn))
    }

    for (typ in matt) {
      if ("lan_manad" %in% diagram) {
        skapa_lan(
          typ, senaste,
          paste0(" i ", intern_varsel_manadtext(senaste)),
          paste0(huvudkontor_txt, " Alla näringsgrenar."),
          format(senaste, "%Y-%m")
        )
      }
      if ("lan_12manader" %in% diagram) {
        skapa_lan(
          typ, fonster12,
          paste0(", tolv månader till och med ", intern_varsel_manadtext(senaste)),
          paste0(huvudkontor_txt, " Alla näringsgrenar, ", intern_varsel_intervalltext(fonster12), "."),
          paste0("12man_", format(senaste, "%Y-%m"))
        )
      }
    }
  }

  # ================================================ Tidsserie ================================================
  if ("tidsserie" %in% diagram) {
    fran <- intern_varsel_tolka_manad(tidsserie_fran, manader, maste_finnas = FALSE)
    for (typ in matt) {
      per1000 <- typ == "per_1000"
      for (kod in region_vekt) {
        df <- varsel |>
          dplyr::filter(regionkod == kod, manad >= fran, manad <= senaste) |>
          dplyr::group_by(regionkod, manad) |>
          dplyr::summarise(antal = sum(antal, na.rm = TRUE), .groups = "drop") |>
          dplyr::arrange(manad)
        if (per1000) df <- per_1000_tillagg(df, ss_ar(df$manad)) else df$varde <- df$antal
        if (hoppa_over(df, "varde", paste0("tidsserien", intern_varsel_i_region(kod, kortnamn(kod))))) next
        df <- dplyr::mutate(df, manad_ar = factor(intern_varsel_manadtext(manad, kort = TRUE),
                                                  levels = intern_varsel_manadtext(manad, kort = TRUE)))
        filnamn <- paste0("varsel_tidsserie_", intern_varsel_filnamnsdel(kortnamn(kod)), tagg_per1000(typ), ".png")
        gg <- rddiagram::SkapaLinjeDiagram(
          skickad_df = df,
          skickad_x_var = "manad_ar",
          skickad_y_var = "varde",
          diagram_titel = paste0(
            if (per1000) "Personer berörda av varsel per 1 000 sysselsatta och månad" else "Personer berörda av varsel per månad",
            intern_varsel_i_region(kod, kortnamn(kod))
          ),
          diagram_capt = capt(paste0(
            if (per1000) "Per 1 000 sysselsatta (SCB, dagbefolkning, årets nivå). " else "",
            huvudkontor_txt, " Alla näringsgrenar."
          )),
          manual_color = diag_fargvekt %||% rddiagram::diagramfarger("rd_gron")[1],
          manual_y_axis_title = "",
          x_axis_visa_var_xe_etikett = 12,
          stodlinjer_avrunda_fem = stodlinjer_avrunda_fem && !per1000,
          output_mapp = utmapp,
          filnamn_diagram = filnamn,
          lagg_pa_logga = visa_logga_i_diagram,
          logga_path = logga_sokvag,
          skriv_till_diagramfil = skriv_diagramfil
        )
        lagg_till(gg, sub("\\.png$", "", filnamn))
      }
    }
  }

  # ================================================ Näringsgrenar ============================================
  if (any(c("bransch_manad", "bransch_12manader") %in% diagram)) {
    sni_senaste <- unique(varsel$sni_version[varsel$manad == senaste])
    bransch_txt <- if (branschindelning == "rd") {
      " Region Dalarnas branschindelning."
    } else {
      paste0(" Näringsgrenar enligt ", sni_senaste, ".")
    }
    for (kod in region_vekt) {
      skapa_bransch <- function(manader_valda, titel, extra_capt, filnamn_del) {
        df <- varsel |>
          dplyr::filter(regionkod == kod, manad %in% manader_valda) |>
          (\(d) if (branschindelning == "rd") intern_varsel_bransch_rd(d) else d)() |>
          dplyr::group_by(sni_kod, bransch) |>
          dplyr::summarise(antal = sum(antal, na.rm = TRUE), .groups = "drop") |>
          (\(d) if (uteslut_branscher_utan_varsel) dplyr::filter(d, antal != 0) else d)() |>
          dplyr::mutate(bransch_etikett = stringr::str_wrap(stringr::str_trunc(bransch, 76), 38))
        if (hoppa_over(df, "antal", paste0("näringsgrensdiagrammet", intern_varsel_i_region(kod, kortnamn(kod))))) {
          return(invisible(NULL))
        }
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
          paste0(huvudkontor_txt, bransch_txt),
          format(senaste, "%Y-%m")
        )
      }
      if ("bransch_12manader" %in% diagram) {
        # bara månader med samma indelning som den senaste (annars betyder bokstäverna olika saker)
        samma_sni <- manader[varsel$sni_version[match(manader, varsel$manad)] == sni_senaste]
        manader_bransch <- if (branschindelning == "rd") fonster12 else intersect(fonster12, samma_sni)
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
          paste0(huvudkontor_txt, if (branschindelning == "rd") paste0(bransch_txt, " ", intern_varsel_intervalltext(manader_bransch), ".") else extra),
          paste0("12man_", format(senaste, "%Y-%m"))
        )
      }
    }
  }

  if (isTRUE(returnera_figur)) return(gg_list)
  invisible(NULL)
}
