#' Diagram: skillnad i antal sysselsatta per bransch, jämfört med tidigare månad
#'
#' Diagram för skillnad i antal sysselsatta per bransch, jämfört med ett
#' valbart antal månader tillbaka (standard 12 månader/ett år). Förändringen kan
#' visas som antal (standard) eller som procentuell förändring, och branscherna
#' kan sorteras efter förändringen. Motsvarande diagram för kvartal är
#' [diag_bas_syss_per_bransch_kvartal_jmfr_1ar_tillbaka_scb()].
#'
#' @param region_vekt Region.
#' @param dela_upp_pa Hur förändringen ska delas upp: `"kön och bakgrund"` (standard: kvinnor/män i en panel för
#'   inrikes och en för utrikes födda), `"kön"` (kvinnor och män), `"bakgrund"` (inrikes och utrikes födda) eller
#'   `"ingen"` (bara totalen per bransch).
#' @param forandring `"antal"` (standard) visar skillnaden i antal sysselsatta, `"procent"` den procentuella
#'   förändringen jämfört med den tidigare månaden. Bransch där antalet var 0 (eller saknades) den tidigare
#'   månaden får inget procenttal och visas inte.
#' @param sortera_bransch `"ingen"` (standard, branscherna i bokstavsordning), `"fallande"` (störst förändring
#'   överst) eller `"stigande"` (minst förändring överst). Sorteringen görs på branschens totala förändring
#'   över de grupper som visas (vid procent på de summerade värdena, inte ett medelvärde av procenttal), så att
#'   alla paneler får samma ordning.
#' @param kon_klartext Välj bland `"kvinnor"`, `"män"`, `"totalt"` - vilka som ska visas. Används bara när
#'   `dela_upp_pa` delar upp på kön (`"kön och bakgrund"` eller `"kön"`).
#' @param diagram_capt Diagrammets källtext.
#' @param utmapp Mapp där diagram ska sparas. Måste finnas om `skriv_diagramfil = TRUE`.
#' @param diag_fargvekt Valfri färgvektor.
#' @param tid_koder `"9999"` = senaste månad.
#' @param visa_logga_i_diagram TRUE om logga ska visas i diagrammet.
#' @param logga_sokvag Sökväg till logga.
#' @param returnera_data Skall data returneras till global environment.
#' @param manader_diagramtitel_kortnamn Förkorta månadsnamnen i diagramtiteln.
#' @param jamfor_antal_manader_bakat Hur många månader tillbaka som jämförelsen görs mot.
#' @param dagbefolkning Om FALSE visas nattbefolkning (boende), TRUE = dagbefolkning (arbetsställe).
#' @param stodlinjer_avrunda_fem Avrunda stödlinjerna till närmaste femtal.
#' @param skriv_diagramfil TRUE om diagram ska skrivas till fil.
#' @param ta_bort_diagramtitel FALSE så skrivs ingen diagramtitel ut.
#' @param visa_dataetiketter Visa dataetiketter i diagrammet.
#' @param demo Sätts till TRUE om man bara vill se ett exempel på diagrammet i webbläsaren.
#'
#' @return En namngiven lista med ett `ggplot`-objekt.
#' @export
diag_bas_syss_per_bransch_manad_jmfr_1ar_tillbaka_scb <- function(
    region_vekt = "20",
    dela_upp_pa = c("kön och bakgrund", "kön", "bakgrund", "ingen"),
    forandring = c("antal", "procent"),
    sortera_bransch = c("ingen", "fallande", "stigande"),
    kon_klartext = c("kvinnor", "män"),
    diagram_capt = "Källa: SCB:s öppna statistikdatabas\nBearbetning: Samhällsanalys, Region Dalarna",
    utmapp = rdverktyg::utskriftsmapp(),
    diag_fargvekt = NA,
    tid_koder = "9999",
    visa_logga_i_diagram = TRUE,
    logga_sokvag = NA,
    returnera_data = FALSE,
    manader_diagramtitel_kortnamn = TRUE,
    jamfor_antal_manader_bakat = 12,
    dagbefolkning = TRUE,
    stodlinjer_avrunda_fem = TRUE,
    skriv_diagramfil = TRUE,
    ta_bort_diagramtitel = FALSE,
    visa_dataetiketter = FALSE,
    demo = FALSE
    ) {

  # om parametern demo är satt till TRUE så öppnas en flik i webbläsaren med ett exempel på hur diagrammet ser ut och därefter avslutas funktionen
  # demofilen måste läggas upp på webben för att kunna öppnas, vi lägger den på Region Dalarnas github-repo som heter utskrivna_diagram
  if (demo){
    demo_url <-
      c("https://region-dalarna.github.io/utskrivna_diagram/bas_syss_Dalarna_augusti_ar2024_jmfrt_med_augusti_ar2024.png")
    purrr::walk(demo_url, ~browseURL(.x))
    if (length(demo_url) > 1) cat(paste0(length(demo_url), " diagram har öppnats i webbläsaren."))
    rdverktyg::stop_tyst()
  }

  dela_upp_pa <- match.arg(dela_upp_pa)
  forandring <- match.arg(forandring)
  sortera_bransch <- match.arg(sortera_bransch)
  intern_bas_syss_kontrollera_kon(kon_klartext)

  utmapp <- intern_sakerstall_utmapp(utmapp, skriv_diagramfil)

  variabel_dag_nattbefolkning <- if (dagbefolkning) "sysselsatta efter arbetsställets belägenhet" else "sysselsatta efter bostadens belägenhet"

  # Länk till tabell: https://www.statistikdatabasen.scb.se/pxweb/sv/ssd/START__AM__AM0210__AM0210B/ArbStDoNMNN/
  # (samma tabell, TAB3784, som används i diag_sysselsatta_forandring_bransch_scb/_kommun_scb)
  # Räknar ut vilken månad som ska jämföras mot (N månader bakåt), samma
  # teknik som i diag_bas_arbloshet_manad_jmfr_1ar_tillbaka_scb.
  giltiga_manader <- pxweb2r::pxweb2_get_values("TAB3784", "Tid", quiet = TRUE)$code
  tid_nu <- if (tid_koder == "9999") max(giltiga_manader) else tid_koder
  idx_nu <- which(giltiga_manader == tid_nu)
  idx_da <- idx_nu - jamfor_antal_manader_bakat
  tid_hamta <- unique(c(tid_nu, giltiga_manader[idx_da]))

  bas_syss_df <- pxweb2r::pxweb2_get_data(
    table = "TAB3784",
    query = list(
      Region = region_vekt,
      Kon = "*",
      SNI2007 = "*",
      Fodelseregion = "*",
      ContentsCode = variabel_dag_nattbefolkning,
      Tid = tid_hamta
    ), quiet = TRUE) |>
    dplyr::rename(regionkod = region_kod, sni2007kod = `näringsgren sni 2007_kod`) |>
    dplyr::rename(varde = value) |>
    dplyr::select(-tabellinnehåll) |>
    rdverktyg::manader_bearbeta_scbtabeller()

  # Raderna följer frågeordningen i tid_hamta (senaste månaden först), inte tiden. Utan sortering pekade
  # manad_nu/manad_da och årtalen i titeln åt fel håll: diff blev äldre månad minus senaste (minustecken
  # där sysselsättningen ökat) och titeln "aug år 2025 jämfört med aug år 2026".
  bas_syss_df <- dplyr::arrange(bas_syss_df, as.character(tid))

  manad_nu <- as.character(dplyr::last(bas_syss_df$tid))
  manad_da <- as.character(dplyr::first(bas_syss_df$tid))

  # texter till diagramtitel och filnamn: månad (förkortad om manader_diagramtitel_kortnamn) och år
  period_txt <- function(tid_kod) {
    rad <- bas_syss_df[bas_syss_df$tid == tid_kod, ][1, ]
    manad <- as.character(rad$månad)
    if (manader_diagramtitel_kortnamn) manad <- stringr::str_sub(manad, 1, 3)
    list(kod = tid_kod, titel = paste0(manad, " år ", rad$år), fil = paste0(manad, "_ar", rad$år))
  }

  intern_bas_syss_bransch_jmfr(
    bas_df = dplyr::select(bas_syss_df, regionkod, region, `näringsgren SNI 2007`, sni2007kod, kön,
                           födelseregion, tid, varde),
    nu = period_txt(manad_nu),
    da = period_txt(manad_da),
    dela_upp_pa = dela_upp_pa,
    kon_klartext = kon_klartext,
    forandring = forandring,
    sortera_bransch = sortera_bransch,
    dagbefolkning = dagbefolkning,
    diagram_capt = diagram_capt,
    utmapp = utmapp,
    diag_fargvekt = diag_fargvekt,
    visa_logga_i_diagram = visa_logga_i_diagram,
    logga_sokvag = logga_sokvag,
    returnera_data = returnera_data,
    stodlinjer_avrunda_fem = stodlinjer_avrunda_fem,
    skriv_diagramfil = skriv_diagramfil,
    ta_bort_diagramtitel = ta_bort_diagramtitel,
    visa_dataetiketter = visa_dataetiketter
  )
}
