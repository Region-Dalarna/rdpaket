#' Diagram: BNP-förändring
#'
#' Ett stapeldiagram över den procentuella förändringen i Sveriges BNP
#' jämfört med föregående kvartal (säsongrensad volymförändring). Data
#' laddas automatiskt ned från SCB:s öppna statistikdatabas.
#'
#' @param utmapp Mapp där figuren sparas. Måste finnas om
#'   `skriv_diagramfil = TRUE`.
#' @param skriv_diagramfil Skall figuren sparas.
#' @param returnera_data Skall data läggas i R-studios globala miljö.
#' @param returnera_figur Skall en lista med figuren returneras.
#' @param ta_bort_diagramtitel TRUE om diagramtiteln ska tas bort.
#' @param ta_bort_caption TRUE om diagramtexten (caption) ska tas bort.
#' @param diag_fargvekt Vilka färger som ska användas i diagrammet.
#' @param startar Startår för diagrammet. Data finns från 1980.
#' @param visa_etikett Visa var n:te x-etikett (8 ger vartannat år, räknat från första
#'   kvartalet). Etiketterna skrivs på två rader, t.ex. "kvartal 1" över "2020". Det senaste
#'   kvartalet har alltid en etikett.
#' @param ta_bort_nast_sista_etikett `TRUE` tar bort den etikett som står närmast före
#'   det senaste kvartalets etikett när de annars hamnar för nära varandra (närmare än
#'   `visa_etikett / 2` staplar), så att de inte krockar.
#' @param x_axis_lutning Lutning på x-axelns etiketter (grader). Standard 0 (vågrätt).
#' @param data_namm Namn på dataobjektet som läggs i globala miljön om
#'   `returnera_data = TRUE`.
#'
#' @return En namngiven lista med ett `ggplot`-objekt.
#' @export
diag_BNP_forandring_SCB <- function(utmapp = rdverktyg::utskriftsmapp(),
                                    skriv_diagramfil = TRUE,
                                    returnera_data = FALSE,
                                    returnera_figur = TRUE,
                                    ta_bort_diagramtitel = FALSE,
                                    ta_bort_caption = FALSE,
                                    diag_fargvekt = rddiagram::diagramfarger("rus_sex"),
                                    startar = "2016",
                                    visa_etikett = 8,
                                    ta_bort_nast_sista_etikett = TRUE,
                                    x_axis_lutning = 0,
                                    data_namm = "BNP_df")  {
  
  utmapp <- intern_sakerstall_utmapp(utmapp, skriv_diagramfil)
  gg_list <- list()
  
  BNP_df <- pxweb2r::pxweb2_get_data(
    table = "TAB4553",
    query = list(
      Anvandningstyp = "- BNP till marknadspris",
      ContentsCode   = "Säsongrensad, volymförändring föregående period, procent",
      Tid            = "*"
    ), quiet = TRUE) |>
    dplyr::rename("Säsongrensad, volymförändring föregående period, procent" = value) |>
    dplyr::select(-tabellinnehåll)
  
  BNP_df <- BNP_df |>
    dplyr::mutate(ar = substr(kvartal, 1, 4),
                  ar_kvartal = kvartal,
                  kvartal = substr(kvartal, 5, 6)) |>
    dplyr::rename("Sasongsransad_forandring" = `Säsongrensad, volymförändring föregående period, procent`) |>
    dplyr::mutate(kvartal_ar = paste0(kvartal, " ", ar)) |>
    dplyr::mutate(kvartal = dplyr::case_when(
      kvartal == "K1" ~ "kvartal ett",
      kvartal == "K2" ~ "kvartal två",
      kvartal == "K3" ~ "kvartal tre",
      TRUE            ~ "kvartal fyra"))
  
  if (returnera_data == TRUE) {
    assign(data_namm, BNP_df, envir = .GlobalEnv)
  }
  
  diagram_capt <- "Källa: SCB:s öppna statistikdatabas.\nBearbetning: Samhällsanalys, Region Dalarna."
  diagramtitel <- "Procentuell förändring i Sveriges BNP jämfört med föregående kvartal"
  diagramtitel <- stringr::str_wrap(diagramtitel, 40)
  diagramfilnamn <- "BNP.png"
  
  if (ta_bort_diagramtitel == TRUE) {
    diagramtitel <- NULL
  }
  if (ta_bort_caption == TRUE) {
    diagram_capt <- NULL
  }
  
  BNP_df$kvartal_ar <- factor(BNP_df$kvartal_ar,
                              levels = unique(BNP_df$kvartal_ar),  # behåll ordning i första förekomst
                              ordered = TRUE)
  
  # X-etiketter: "kvartal 1" över "2020", vågrätt. Det är tydligare än "K1 2020" (alla förstår
  # inte att K är kvartal) och tar mindre höjd än lutande etiketter, som annars krockade med
  # källtexten och lämnade luft under diagramytan. Vilka staplar som får etikett bestäms här
  # (var n:te, samt alltid det senaste kvartalet) i stället för av SkapaStapelDiagram().
  gg_obj <- rddiagram::SkapaStapelDiagram(
    skickad_df = BNP_df |> dplyr::filter(ar >= startar),
    skickad_x_var = "kvartal_ar",
    skickad_y_var = "Sasongsransad_forandring",
    stodlinjer_avrunda_fem = TRUE,
    manual_color = diag_fargvekt,
    diagram_titel = diagramtitel,
    x_axis_sort_value = FALSE,
    manual_y_axis_title = "procent",
    x_axis_lutning = x_axis_lutning,
    diagram_capt = diagram_capt,
    output_mapp = utmapp,
    filnamn_diagram = diagramfilnamn,
    skriv_till_diagramfil = FALSE)

  x_nivaer <- levels(droplevels(BNP_df$kvartal_ar[BNP_df$ar >= startar]))
  brytpunkter <- intern_bnp_etikettplatser(length(x_nivaer), visa_etikett, ta_bort_nast_sista_etikett)
  gg_obj <- suppressMessages(
    gg_obj + ggplot2::scale_x_discrete(
      expand = c(0, 0),
      breaks = x_nivaer[brytpunkter],
      labels = sub("^K(\\d) (\\d{4})$", "kvartal \\1\n\\2", x_nivaer[brytpunkter])
    )
  )
  # Den sista etiketten högerjusteras så att den inte klipps av i diagrammets högerkant
  if (length(brytpunkter) > 1 && x_axis_lutning == 0) {
    # (ggplot2 varnar för vektoriserad hjust i element_text(), men det fungerar för axeltext)
    gg_obj <- gg_obj + suppressWarnings(ggplot2::theme(
      axis.text.x = ggplot2::element_text(hjust = c(rep(0.5, length(brytpunkter) - 1), 1))
    ))
  }
  if (skriv_diagramfil) rddiagram::skriv_diagram_fran_skrivinfo(gg_obj)

  gg_list <- c(gg_list, list(gg_obj))
  names(gg_list) <- diagramfilnamn |> stringr::str_remove(".png")
  
  if (returnera_figur == TRUE) return(gg_list)
}
# Vilka av n staplar som får x-etikett: var `steg`:e från första, samt alltid den sista. Ligger den
# sista närmare än steg/2 staplar från närmaste etikett före den tas den bort (om
# `ta_bort_nast_sista`), annars skulle de två etiketterna krocka.
#' @noRd
intern_bnp_etikettplatser <- function(n, steg, ta_bort_nast_sista = TRUE) {
  if (n == 0) return(integer())
  platser <- seq(1L, n, by = steg)
  if (!n %in% platser) {
    if (ta_bort_nast_sista && length(platser) > 1 && (n - utils::tail(platser, 1)) < steg %/% 2) {
      platser <- utils::head(platser, -1)
    }
    platser <- c(platser, n)
  }
  platser
}
