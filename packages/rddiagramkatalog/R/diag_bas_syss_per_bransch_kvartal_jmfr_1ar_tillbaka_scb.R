#' Diagram: skillnad i antal sysselsatta per bransch, jämfört med tidigare kvartal
#'
#' Diagram för skillnad i antal sysselsatta per bransch, jämfört med ett
#' valbart antal kvartal tillbaka (standard 4 kvartal/ett år). Förändringen kan
#' visas som antal (standard) eller som procentuell förändring, och branscherna
#' kan sorteras efter förändringen. Kvartalsdata är inte säsongsrensade, så
#' jämförelsen mot samma kvartal ett år tillbaka (standard) är den som är
#' rättvisande; en jämförelse mot närmast föregående kvartal påverkas av
#' säsongsvariation. Data är SCB:s preliminära BAS-statistik per kvartal
#' (TAB3786, från 2020 kvartal 1). Motsvarande diagram för månader är
#' [diag_bas_syss_per_bransch_manad_jmfr_1ar_tillbaka_scb()].
#'
#' @param region_vekt Region.
#' @param dela_upp_pa Hur förändringen ska delas upp: `"kön och bakgrund"` (standard: kvinnor/män i en panel för
#'   inrikes och en för utrikes födda), `"kön"` (kvinnor och män), `"bakgrund"` (inrikes och utrikes födda) eller
#'   `"ingen"` (bara totalen per bransch).
#' @param forandring `"antal"` (standard) visar skillnaden i antal sysselsatta, `"procent"` den procentuella
#'   förändringen jämfört med det tidigare kvartalet. Bransch där antalet var 0 (eller saknades) det tidigare
#'   kvartalet får inget procenttal och visas inte.
#' @param sortera_bransch `"ingen"` (standard, branscherna i bokstavsordning), `"fallande"` (störst förändring
#'   överst) eller `"stigande"` (minst förändring överst). Sorteringen görs på branschens totala förändring
#'   över de grupper som visas (vid procent på de summerade värdena, inte ett medelvärde av procenttal), så att
#'   alla paneler får samma ordning.
#' @param kon_klartext Välj bland `"kvinnor"`, `"män"`, `"totalt"` - vilka som ska visas. Används bara när
#'   `dela_upp_pa` delar upp på kön (`"kön och bakgrund"` eller `"kön"`).
#' @param diagram_capt Diagrammets källtext.
#' @param utmapp Mapp där diagram ska sparas. Måste finnas om `skriv_diagramfil = TRUE`.
#' @param diag_fargvekt Valfri färgvektor.
#' @param tid_koder `"9999"` = senaste kvartal, annars en kvartalskod, t.ex. `"2026K2"`.
#' @param visa_logga_i_diagram TRUE om logga ska visas i diagrammet.
#' @param logga_sokvag Sökväg till logga.
#' @param returnera_data Skall data returneras till global environment.
#' @param jamfor_antal_kvartal_bakat Hur många kvartal tillbaka som jämförelsen görs mot (standard 4 = samma
#'   kvartal ett år tillbaka).
#' @param dagbefolkning Om FALSE visas nattbefolkning (boende), TRUE = dagbefolkning (arbetsställe).
#' @param stodlinjer_avrunda_fem Avrunda stödlinjerna till närmaste femtal.
#' @param skriv_diagramfil TRUE om diagram ska skrivas till fil.
#' @param ta_bort_diagramtitel FALSE så skrivs ingen diagramtitel ut.
#' @param visa_dataetiketter Visa dataetiketter i diagrammet.
#'
#' @return En namngiven lista med ett `ggplot`-objekt.
#' @export
diag_bas_syss_per_bransch_kvartal_jmfr_1ar_tillbaka_scb <- function(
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
    jamfor_antal_kvartal_bakat = 4,
    dagbefolkning = TRUE,
    stodlinjer_avrunda_fem = TRUE,
    skriv_diagramfil = TRUE,
    ta_bort_diagramtitel = FALSE,
    visa_dataetiketter = FALSE
    ) {

  dela_upp_pa <- match.arg(dela_upp_pa)
  forandring <- match.arg(forandring)
  sortera_bransch <- match.arg(sortera_bransch)
  intern_bas_syss_kontrollera_kon(kon_klartext)

  utmapp <- intern_sakerstall_utmapp(utmapp, skriv_diagramfil)

  variabel_dag_nattbefolkning <- if (dagbefolkning) "sysselsatta efter arbetsställets belägenhet" else "sysselsatta efter bostadens belägenhet"

  # TAB3786 = "Sysselsatta 15-74 år efter region, kön, näringsgren (SNI 2007) och födelseregion.
  # Preliminär statistik. Kvartal" (AM0210/AM0210B), kvartalsmotsvarigheten till månadstabellen TAB3784
  # som används i diag_bas_syss_per_bransch_manad_jmfr_1ar_tillbaka_scb(). Samma variabler och koder.
  # Räknar ut vilket kvartal som ska jämföras mot (N kvartal bakåt).
  giltiga_kvartal <- sort(pxweb2r::pxweb2_get_values("TAB3786", "Tid", quiet = TRUE)$code)
  tid_nu <- if (tid_koder == "9999") max(giltiga_kvartal) else tid_koder
  idx_nu <- which(giltiga_kvartal == tid_nu)
  if (length(idx_nu) != 1) {
    stop("tid_koder = \"", tid_koder, "\" finns inte i tabellen. Giltiga kvartal: ",
         dplyr::first(giltiga_kvartal), " till ", dplyr::last(giltiga_kvartal), ".", call. = FALSE)
  }
  idx_da <- idx_nu - jamfor_antal_kvartal_bakat
  if (idx_da < 1) {
    stop("Det finns inget kvartal ", jamfor_antal_kvartal_bakat, " kvartal före ", tid_nu,
         " i tabellen (första kvartalet är ", dplyr::first(giltiga_kvartal), ").", call. = FALSE)
  }
  tid_hamta <- unique(c(tid_nu, giltiga_kvartal[idx_da]))

  bas_syss_df <- pxweb2r::pxweb2_get_data(
    table = "TAB3786",
    query = list(
      Region = region_vekt,
      Kon = "*",
      SNI2007 = "*",
      Fodelseregion = "*",
      ContentsCode = variabel_dag_nattbefolkning,
      Tid = tid_hamta
    ), quiet = TRUE) |>
    dplyr::rename(regionkod = region_kod, sni2007kod = `näringsgren sni 2007_kod`,
                  tid = kvartal, varde = value)

  # texter till diagramtitel och filnamn, t.ex. "kvartal 3 år 2026" och "kvartal3_ar2026"
  period_txt <- function(tid_kod) {
    ar <- stringr::str_sub(tid_kod, 1, 4)
    kvartal <- stringr::str_sub(tid_kod, 6, 6)
    list(kod = tid_kod, titel = paste0("kvartal ", kvartal, " år ", ar), fil = paste0("kvartal", kvartal, "_ar", ar))
  }

  intern_bas_syss_bransch_jmfr(
    bas_df = dplyr::select(bas_syss_df, regionkod, region, `näringsgren SNI 2007`, sni2007kod, kön,
                           födelseregion, tid, varde),
    nu = period_txt(tid_nu),
    da = period_txt(giltiga_kvartal[idx_da]),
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
