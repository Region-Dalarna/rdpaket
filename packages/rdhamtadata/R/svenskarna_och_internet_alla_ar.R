# Läser flera års tabellbilagor från Internetstiftelsen (Svenskarna och internet m.fl.) och binder
# ihop dem till en gemensam lång tibble. Används av hamta_svenskarna_och_internet_internetstiftelsen()
# när `ar` anges - utan `ar` används i stället den ursprungliga, enklare inläsningen i
# svenskarna_och_internet.R (som bara klarar ett års Novus-uppställning), för att inte ändra
# funktionens standardbeteende för befintliga anrop.
#
# Filerna har haft sex olika uppställningar över åren, alla hanterade här:
#   1. Novus-uppställningen 2021-2026 (intern_soi_las_novus()), i två varianter som kan blandas
#      mellan flikarna i samma fil (t.ex. AI-studien 2023 saknar "Cellinnehåll"-raden).
#   2. Korstabellerna 2019-2020 (intern_soi_las_korstabell()).
#   3. Publiceringstabellerna 2016-2017 (intern_soi_las_publiceringstabell()).
#   4. Portaltabellerna 2018 (intern_soi_las_portaltabell()).
#   5. Svenskarna och internet 2015 (intern_soi_las_tabeller_2015()).
#   6. Diagramunderlag (intern_soi_las_diagramunderlag(), t.ex. Pensionärerna och internet 2014,
#      Alla generationer 2018) - läses bara när manifestet anger uppstallning = "diagramunderlag",
#      eftersom läsaren annars skulle tolka nästan vad som helst, men inte alltid rätt.
#
#   7. Skolbarnen 2018 (intern_soi_las_skolbarn()): elevålder x kön i kolumnerna, frågor i kolumn 1
#      och svarsalternativ i kolumn 2. Eleverna och internet 2014 läses som diagramunderlag, med
#      flera diagram per flik delade av intern_soi_dela_diagramblock().
#
# Filer som inte känns igen ger en varning och en tom tibble - de skrivs ut i en samlad varning
# efter inläsningen i stället för att avbryta hela anropet.

# ---- Manifest: vilka filer som finns, och vilka som räknas som kärndata ----

# Kärndata = den årliga huvudundersökningen Svenskarna och internet, utan Barnen/Eleverna/
# Pensionärerna/Skolbarnen (egna undersökningar för andra åldersgrupper), Valspecialer och
# engångsstudier (AI, källkritik, digitalt utanförskap, sociala medier efter döden). 2014 saknar
# kärndata helt (bara Pensionärerna och Eleverna gavs ut det året).
#
# Byggd för hand från data/tabellbilagor_inventering.csv (se rProjekt/internetstiftelsen) i
# stället för att skrapa rapportsidorna live vid varje anrop - snabbare och mer robust, men måste
# uppdateras för hand när en ny rapport kommer (samma princip som standardvärdet för `url` i
# hamta_svenskarna_och_internet_internetstiftelsen()).
#' @noRd
intern_soi_manifest <- function() {
  u <- "https://svenskarnaochinternet.se/app/uploads"
  w <- "https://www.iis.se/docs"  # äldre filer (2015-2017) finns bara kvar via Wayback Machine

  tibble::tribble(
    ~ar,   ~karna, ~rapport,                                     ~filnamn,                                                             ~url,                                                                            ~uppstallning,
    2013L, TRUE,  "Svenskarna och internet 2013",                "diagramunderlag-soi2013-1.xlsx",                                     paste0(u, "/2023/10/diagramunderlag-soi2013-1.xlsx"),                           "diagramunderlag",
    2014L, FALSE, "Eleverna och internet 2014",                  "diagram-eleverna-och-internet-2014.xlsx",                            paste0(u, "/2023/09/diagram-eleverna-och-internet-2014.xlsx"),                  "diagramunderlag",
    2014L, FALSE, "Pensionärerna och internet 2014",              "pensionarerna-och-internet-2014-diagramunderlag.xlsx",               paste0(u, "/2023/09/pensionarerna-och-internet-2014-diagramunderlag.xlsx"),     "diagramunderlag",
    2015L, TRUE,  "Svenskarna och internet 2015",                "Tabeller_Svenskarna_och_internet_2015.xlsx",                         paste0(w, "/Tabeller_Svenskarna_och_internet_2015.xlsx"),                       NA_character_,
    2016L, FALSE, "Eleverna och internet 2016",                  "eoi2016-tabeller.xlsx",                                              paste0(u, "/2023/09/eoi2016-tabeller.xlsx"),                                    NA_character_,
    2016L, TRUE,  "Svenskarna och internet 2016",                "Tabellbilaga_Soi2016_Svarat.xlsx",                                   paste0(w, "/Tabellbilaga_Soi2016_Svarat.xlsx"),                                 NA_character_,
    2017L, TRUE,  "Svenskarna och internet 2017",                "publiceringstabeller-soi2017.xlsx",                                  paste0(u, "/2019/09/publiceringstabeller-soi2017.xlsx"),                        NA_character_,
    2017L, FALSE, "Eleverna och internet 2017",                  "elevtabeller-eoi2017.xlsx",                                          paste0(u, "/2019/09/elevtabeller-eoi2017.xlsx"),                                NA_character_,
    2017L, TRUE,  "Svenskarna och internet 2017",                "Soi2017_fordelat_pa_NUTS2_omraden.xlsx",                             paste0(w, "/Soi2017_fordelat_pa_NUTS2_omraden.xlsx"),                           NA_character_,
    2017L, TRUE,  "Svenskarna och internet 2017",                "tabell-soi2017-kon-alder.xlsx",                                      paste0(w, "/tabell-soi2017-kon-alder.xlsx"),                                    NA_character_,
    2018L, FALSE, "Skolbarnen och internet 2018",                "tabellbilaga-skolbarnen-2018.xlsx",                                  paste0(u, "/2023/11/tabellbilaga-skolbarnen-2018.xlsx"),                        NA_character_,
    2018L, TRUE,  "Svenskarna och internet 2018",                "tabellbilaga-soi2018.xlsx",                                          paste0(u, "/2019/09/tabellbilaga-soi2018.xlsx"),                                NA_character_,
    2018L, TRUE,  "Svenskarna och internet 2018",                "tabellbilaga-alla-generationer-soi2018.xlsx",                        paste0(u, "/2019/09/tabellbilaga-alla-generationer-soi2018.xlsx"),              "diagramunderlag",
    2018L, FALSE, "Valspecial 2018",                             "Soi_valspecial_2018_tabellbilaga.xlsx",                              paste0(w, "/Soi_valspecial_2018_tabellbilaga.xlsx"),                            NA_character_,
    2019L, FALSE, "Barnen och internet 2019",                    "barnen-och-internet-2019-tabell-barn-0-10-ar.xlsx",                  paste0(u, "/2019/11/barnen-och-internet-2019-tabell-barn-0-10-ar.xlsx"),        NA_character_,
    2019L, FALSE, "Barnen och internet 2019",                    "barnen-och-internet-2019-tabell-ungdomar-11-19-ar.xlsx",             paste0(u, "/2019/11/barnen-och-internet-2019-tabell-ungdomar-11-19-ar.xlsx"),   NA_character_,
    2019L, TRUE,  "Svenskarna och internet 2019",                "tabellbilaga-soi2019.xlsx",                                          paste0(u, "/2019/10/tabellbilaga-soi2019.xlsx"),                                NA_character_,
    2020L, FALSE, "Digitalt utanförskap 2020 Q1",                "soi2020-q1-digitalt-utanforskap.xlsx",                               paste0(u, "/2020/06/soi2020-q1-digitalt-utanforskap.xlsx"),                     NA_character_,
    2020L, TRUE,  "Svenskarna och internet 2020",                "svenskarna-och-internet-2020-tabell-q1.xlsx",                        paste0(u, "/2020/11/svenskarna-och-internet-2020-tabell-q1.xlsx"),              NA_character_,
    2020L, TRUE,  "Svenskarna och internet 2020",                "svenskarna-och-internet-2020-tabell-q3.xlsx",                        paste0(u, "/2020/11/svenskarna-och-internet-2020-tabell-q3.xlsx"),              NA_character_,
    2021L, TRUE,  "Svenskarna och internet 2021",                "svenskarna-och-internet-2021-tabellbilaga.xlsx",                     paste0(u, "/2022/05/svenskarna-och-internet-2021-tabellbilaga.xlsx"),           NA_character_,
    2022L, TRUE,  "Svenskarna och internet 2022",                "tabellbilaga-svenskarna-och-internet-2022.xlsx",                     paste0(u, "/2022/10/tabellbilaga-svenskarna-och-internet-2022.xlsx"),           NA_character_,
    2022L, FALSE, "Svenskarna och internet: Valspecial 2022",     "svenskarna-och-internet-valspecial-2022-tabellbilaga.xlsx",          paste0(u, "/2022/05/svenskarna-och-internet-valspecial-2022-tabellbilaga.xlsx"), NA_character_,
    2023L, TRUE,  "Svenskarna och internet 2023",                "tabellbilaga-svenskarna-och-internet-2023.xlsx",                     paste0(u, "/2023/10/tabellbilaga-svenskarna-och-internet-2023.xlsx"),           NA_character_,
    2023L, FALSE, "AI-studie Svenskarna och internet 2023",      "tabellbilaga-ai-studie-svenskarna-och-internet-2023.xlsx",           paste0(u, "/2023/10/tabellbilaga-ai-studie-svenskarna-och-internet-2023.xlsx"), NA_character_,
    2024L, FALSE, "Barnen och internet 2024",                    "tabellbilaga-barnen-och-internet-2024.xlsx",                         paste0(u, "/2024/12/tabellbilaga-barnen-och-internet-2024.xlsx"),               NA_character_,
    2024L, FALSE, "Källkritik i Sverige 2024",                   "svenskarna-och-internet-digital-kallkritik-2024-tabellbilaga.xlsx",  paste0(u, "/2024/03/svenskarna-och-internet-digital-kallkritik-2024-tabellbilaga.xlsx"), NA_character_,
    2024L, TRUE,  "Svenskarna och internet 2024",                "tabellbilaga-svenskarna-och-internet-2024.xlsx",                     paste0(u, "/2024/09/tabellbilaga-svenskarna-och-internet-2024.xlsx"),           NA_character_,
    2024L, FALSE, "Svenskarna och AI 2024",                      "svenskarna-och-ai-2024-tabellbilaga.xlsx",                           paste0(u, "/2024/09/svenskarna-och-ai-2024-tabellbilaga.xlsx"),                 NA_character_,
    2025L, FALSE, "Barnen och internet 2025",                    "tabellbilaga-barnen-och-internet-2025.xlsx",                         paste0(u, "/2025/11/tabellbilaga-barnen-och-internet-2025.xlsx"),               NA_character_,
    2025L, TRUE,  "Svenskarna och internet 2025",                "tabellbilaga-svenskarna-och-internet-2025.xlsx",                     paste0(u, "/2025/09/tabellbilaga-svenskarna-och-internet-2025.xlsx"),           NA_character_,
    2025L, FALSE, "Sociala medier efter döden 2025",             "tabellbilaga-sociala-medier-efter-doden-2025.xlsx",                  paste0(u, "/2025/10/tabellbilaga-sociala-medier-efter-doden-2025.xlsx"),        NA_character_,
    2025L, FALSE, "Källkritik i Sverige 2025",                   "tabellbilaga-svenskarna-och-internet-digital-kallkritik-2025.xlsx",  paste0(u, "/2025/03/tabellbilaga-svenskarna-och-internet-digital-kallkritik-2025.xlsx"), NA_character_,
    2026L, TRUE,  "Svenskarna och internet 2026",                "tabellbilaga-svenskarna-och-internet-2026-Final.xlsx",               paste0(u, "/2026/09/tabellbilaga-svenskarna-och-internet-2026-Final.xlsx"),     NA_character_,
    2026L, FALSE, "Svenskarna och internet: Valspecial 2026",     "svenskarna-och-internet-valspecial2026-tabellbilaga.xlsx",           paste0(u, "/2026/04/svenskarna-och-internet-valspecial2026-tabellbilaga.xlsx"), NA_character_,
    2026L, FALSE, "Svenskarna och internet: Valspecial 2026",     "svenskarna-och-internet-valspecial2026-uppfoljning-tabellbilaga.xlsx", paste0(u, "/2026/10/svenskarna-och-internet-valspecial2026-uppfoljning-tabellbilaga.xlsx"), NA_character_
  )
}

# Åren med kärndata, i stigande ordning - används för att tolka ar = "alla" och för felmeddelanden.
#' @noRd
intern_soi_karna_ar <- function() {
  sort(unique(intern_soi_manifest()$ar[intern_soi_manifest()$karna]))
}

# Tolkar `ar`-argumentet till en vektor av heltalsår. `NULL` returneras oförändrat (anroparen tolkar
# då NULL som "använd det gamla, enfilsbaserade beteendet" i stället).
#' @noRd
intern_soi_tolka_ar <- function(ar, rapport) {
  if (is.null(ar)) return(NULL)
  if (identical(ar, "alla")) {
    manifest <- intern_soi_manifest()
    return(sort(unique(manifest$ar[if (identical(rapport, "karna")) manifest$karna else TRUE])))
  }
  as.integer(ar)
}

# ---- Nedladdning, med Wayback Machine som reserv för filer som inte längre finns kvar ----

# xlsx är en zip-fil; en felsida i HTML ska inte sparas som "nedladdad".
#' @noRd
intern_soi_ar_xlsx <- function(fil) {
  file.exists(fil) && identical(readBin(fil, "raw", 2), charToRaw("PK"))
}

#' @noRd
intern_soi_ladda_ner_forsok <- function(url, fil) {
  tryCatch({
    httr2::request(url) |> httr2::req_timeout(120) |> httr2::req_perform(path = fil)
    intern_soi_ar_xlsx(fil)
  }, error = function(e) FALSE)
}

# Laddar ner en manifestfil till `mapp` via den lokala cachen (soi_hamta_fil()): finns filen redan
# och är oförändrad hos Internetstiftelsen laddas den inte ner igen. Faller tillbaka på Wayback
# Machine om originallänken är död (iis.se/docs-filerna från 2015-2017).
#' @noRd
intern_soi_ladda_ner_manifestfil <- function(url, filnamn, mapp, ladda_ner_igen, kontrollera_uppdatering = TRUE) {
  soi_hamta_fil(
    url, file.path(mapp, filnamn), ladda_ner_igen = ladda_ner_igen,
    kontrollera_uppdatering = kontrollera_uppdatering,
    reserv_url = paste0("https://web.archive.org/web/2019id_/", url), validera_xlsx = TRUE
  )
}

# ---- Den generella läsaren: känner igen uppställningen och läser tabellbilagan till en lång tibble ----

#' @noRd
intern_soi_tom_tabellbilaga <- function() {
  tibble::tibble(
    fil = character(), rapport = character(), ar = integer(),
    flik = character(), tabell_nr = integer(), bas = character(), fraga = character(),
    delfraga = character(),
    rad = character(), netto = logical(), kon = character(), grupp = character(),
    kolumn = character(), varde = double(), matt = character(), signifikans = character(),
    ej_redovisad = logical(), n_viktat = double(), n_oviktat = double(),
    rad_nr = integer(), kol_nr = integer()
  )
}

# uppstallning: NA = känn igen automatiskt, eller "diagramunderlag"
#' @noRd
intern_soi_las_tabellbilaga <- function(fil, rapport = NA_character_, ar = NA_integer_, uppstallning = NA_character_) {
  resultat <- tryCatch(
    if (identical(uppstallning, "diagramunderlag")) intern_soi_las_diagramunderlag(fil) else {
      d <- intern_soi_las_novus(fil)
      if (nrow(d) == 0) d <- intern_soi_las_korstabell(fil)
      if (nrow(d) == 0) d <- intern_soi_las_publiceringstabell(fil)
      if (nrow(d) == 0) d <- intern_soi_las_portaltabell(fil)
      if (nrow(d) == 0) d <- intern_soi_las_tabeller_2015(fil)
      if (nrow(d) == 0) d <- intern_soi_las_skolbarn(fil)
      d
    },
    error = function(e) {
      warning(basename(fil), ": kunde inte läsas (", conditionMessage(e), ")", call. = FALSE)
      NULL
    }
  )
  if (is.null(resultat)) return(intern_soi_tom_tabellbilaga())
  if (nrow(resultat) == 0) {
    warning(basename(fil), ": känner inte igen uppställningen", call. = FALSE)
    return(intern_soi_tom_tabellbilaga())
  }
  resultat |>
    dplyr::mutate(fil = basename(fil), rapport = rapport, ar = as.integer(ar), .before = 1)
}

# "Antal oviktade intervjuer", "Antal viktade intervjuer", "Antal intervjuer"
intern_soi_antal_monster <- "^Antal (o?viktade )?intervjuer$"
intern_soi_kon_kolumner <- c("Man", "Kvinna", "Män", "Kvinnor", "Pojkar", "Flickor", "Pojke", "Flicka")

# Variabelnamn före frågetexten, t.ex. "V46H. ", "corona15_1. ", "DKOMP1.A.1. "
intern_soi_variabel_monster <- "^[A-Za-z_]*\\d[A-Za-z0-9_.]*\\.\\s+"

# Grupprubriker med versaler (variant B skriver "Kön", A "KÖN:") och könsuppdelade grupper markerade
# i kon_grupp. .by: kolumnerna som avgränsar ett tabellhuvud.
#' @noRd
intern_soi_stada_grupper <- function(kolumner, .by) {
  kolumner |>
    dplyr::mutate(
      grupp = grupp |> stringr::str_remove(":\\s*$") |> stringr::str_squish() |> stringr::str_to_upper() |> tidyr::replace_na("Totalt"),
      kolumn = stringr::str_squish(kolumn),
      # "KÖN:" utan rubrik för nästa grupp: kolumnerna efter könen hör inte till KÖN
      grupp = dplyr::if_else(grupp == "KÖN" & !kolumn %in% c(intern_soi_kon_kolumner, "Totalt"), "UTAN RUBRIK", grupp)
    ) |>
    # Grupperna "MAN"/"KVINNA" med t.ex. ålderskolumner (ålder x kön): kön läggs i kon och gruppen
    # blir samma som kolumnen har utan könsuppdelning.
    dplyr::mutate(
      kon_grupp = dplyr::if_else(grupp %in% c("MAN", "KVINNA"), stringr::str_to_title(grupp), NA_character_),
      grupp = dplyr::if_else(is.na(kon_grupp), grupp,
                      dplyr::coalesce(grupp[is.na(kon_grupp)][match(kolumn, kolumn[is.na(kon_grupp)])], "UTAN RUBRIK")),
      .by = dplyr::all_of(.by)
    )
}

# Kön som egen variabel i stället för inbakat i grupp/kolumn
#' @noRd
intern_soi_dela_ut_kon <- function(d) {
  d |>
    dplyr::mutate(
      kon = dplyr::case_when(
        !is.na(kon_grupp) ~ kon_grupp,
        stringr::str_detect(grupp, " - (MÄN|MAN|POJKAR)$") ~ "Man",
        stringr::str_detect(grupp, " - (KVINNOR|KVINNA|FLICKOR)$") ~ "Kvinna",
        grupp == "KÖN" & kolumn %in% c("Pojkar", "Pojke", "Män") ~ "Man",
        grupp == "KÖN" & kolumn %in% c("Flickor", "Flicka", "Kvinnor") ~ "Kvinna",
        grupp == "KÖN" ~ kolumn,
        stringr::str_detect(kolumn, "^(MÄN|POJKAR) ") ~ "Man",
        stringr::str_detect(kolumn, "^(KVINNOR|FLICKOR) ") ~ "Kvinna",
        .default = "Totalt"
      ),
      grupp = grupp |>
        stringr::str_remove(" - (MÄN|MAN|KVINNOR|KVINNA|POJKAR|FLICKOR)$") |>
        stringr::str_replace("^KÖN$", "Totalt"),
      kolumn = dplyr::case_when(
        grupp == "Totalt" ~ "Totalt",
        grupp == "VUXNA" ~ "Vuxna 20+ år",
        grupp == "BARN OCH UNGDOMAR" ~ "Barn 8-19 år",
        .default = kolumn
      )
    )
}

#' @noRd
intern_soi_las_novus <- function(fil) {
  flikar <- setdiff(tidyxl::xlsx_sheet_names(fil), "Tabellbeskrivning")

  # Fyllnadsfärg per formatid -> signifikans
  fargkod <- tidyxl::xlsx_formats(fil)$local$fill$patternFill$fgColor$rgb
  signifikans_farg <- c("FFB1CF72" = "hogre", "FFF06B50" = "lagre")

  celler <- tidyxl::xlsx_cells(fil, sheets = flikar) |>
    dplyr::filter(!is_blank, is.na(character) | character != "") |>
    dplyr::select(flik = sheet, row, col, data_type, character, numeric, local_format_id)

  # Tabellstart: "Cellinnehåll"-raden (A) eller två rader ovanför den första Antal-raden i ett
  # block (A och B). I A sammanfaller de.
  kol_a <- celler |>
    dplyr::filter(col == 1, !is.na(character)) |>
    dplyr::mutate(text = stringr::str_squish(character))
  antal_rader <- kol_a |>
    dplyr::filter(stringr::str_detect(text, intern_soi_antal_monster)) |>
    dplyr::group_by(flik) |>
    dplyr::filter(!(row - 1) %in% row) |>
    dplyr::ungroup() |>
    dplyr::transmute(flik, start = row - 2L)
  starter <- kol_a |>
    dplyr::filter(stringr::str_starts(text, "Cellinneh")) |>
    dplyr::transmute(flik, start = row) |>
    dplyr::bind_rows(antal_rader) |>
    dplyr::distinct() |>
    dplyr::arrange(flik, start) |>
    dplyr::group_by(flik) |>
    dplyr::summarise(start = list(start))

  if (nrow(starter) == 0) return(intern_soi_tom_tabellbilaga()[0, -(1:3)])

  # Varje tabell börjar på raden ovanför starten (frågan)
  celler <- celler |>
    dplyr::inner_join(starter, by = "flik") |>
    dplyr::mutate(
      tabell_nr = purrr::map2_int(row, start, \(r, s) findInterval(r, s - 1)),
      rel_rad = row - purrr::map2_int(tabell_nr, start, \(i, s) if (i == 0) NA_integer_ else s[i])
    ) |>
    dplyr::filter(tabell_nr > 0) |>
    dplyr::select(-start)

  # Tabellrubrik: bas + frågetext. Ibland inleds en rad med frågans variabelnamn
  # ("Frg:BOI_ALDGR. Bas: ..." eller "Bas: ...\nFrg:X. Fråga").
  titlar <- celler |>
    dplyr::filter(rel_rad == -1, col == 1) |>
    dplyr::mutate(
      character = dplyr::if_else(stringr::str_detect(character, "(?m)^Frg:"),
                          stringr::str_remove_all(character, "(?m)^Frg:\\s*\\S+?\\.\\s*"), character),
      rader = stringr::str_split_fixed(character, "\r?\n", 2) |> tibble::as_tibble(.name_repair = ~ c("rad1", "rad2"))
    ) |>
    tidyr::unnest(rader) |>
    dplyr::transmute(
      flik, tabell_nr,
      har_bas = stringr::str_starts(rad1, "Bas:"),
      bas = dplyr::if_else(har_bas, stringr::str_squish(stringr::str_remove(rad1, "^Bas:")), NA_character_),
      fraga = dplyr::if_else(har_bas, rad2, character) |> stringr::str_squish() |> dplyr::na_if("")
    ) |>
    dplyr::select(-har_bas)

  # Kolumnrubriker med tillhörande grupprubrik (gäller fram till nästa grupprubrik)
  kolumner <- celler |>
    dplyr::filter(rel_rad == 1, col >= 2) |>
    dplyr::select(flik, tabell_nr, col, kolumn = character) |>
    dplyr::left_join(
      celler |>
        dplyr::filter(rel_rad == 0, col >= 2) |>
        dplyr::select(flik, tabell_nr, col, grupp = character),
      by = c("flik", "tabell_nr", "col")
    ) |>
    dplyr::arrange(flik, tabell_nr, col) |>
    dplyr::group_by(flik, tabell_nr) |>
    tidyr::fill(grupp) |>
    dplyr::ungroup() |>
    intern_soi_stada_grupper(.by = c("flik", "tabell_nr"))

  radetiketter <- celler |>
    dplyr::filter(rel_rad >= 2, col == 1) |>
    dplyr::select(flik, tabell_nr, row, rad = character) |>
    dplyr::mutate(rad = stringr::str_squish(rad))

  # Delfrågor: en rad med bara text i kolumn A efter Antal-raderna. Oftast ett frågebatteri (samma
  # fråga för flera påståenden), där varje påstående har egna svarsrader. Ibland står grupp-,
  # kolumn- och Antal-raderna bara en gång överst i fliken och frågorna under varandra.
  rader_med_tal <- celler |>
    dplyr::filter(rel_rad >= 2, col >= 2, data_type == "numeric") |>
    dplyr::distinct(flik, tabell_nr, row)
  underfragor <- radetiketter |>
    dplyr::filter(!stringr::str_detect(rad, intern_soi_antal_monster)) |>
    dplyr::anti_join(rader_med_tal, by = c("flik", "tabell_nr", "row")) |>
    dplyr::transmute(flik, tabell_nr, row, underfraga = rad, underfraga_rad = row) |>
    # Påståenden som börjar med "…" hör till närmaste fråga ovanför i tabellen
    dplyr::mutate(
      ar_pastaende = stringr::str_detect(underfraga, "^(…|\\.\\.\\.)"),
      huvudfraga = dplyr::if_else(ar_pastaende, NA_character_, underfraga)
    ) |>
    dplyr::group_by(flik, tabell_nr) |>
    tidyr::fill(huvudfraga) |>
    dplyr::ungroup() |>
    dplyr::mutate(huvudfraga = dplyr::if_else(ar_pastaende, huvudfraga, NA_character_)) |>
    dplyr::select(-ar_pastaende)

  varden <- celler |>
    dplyr::filter(rel_rad >= 2, col >= 2, data_type == "numeric") |>
    dplyr::select(flik, tabell_nr, row, col, varde = numeric, local_format_id) |>
    dplyr::left_join(radetiketter, by = c("flik", "tabell_nr", "row")) |>
    dplyr::left_join(kolumner, by = c("flik", "tabell_nr", "col"))

  # Varje underfråga blir en egen tabell (tabell_nr numreras om per flik) med underfrågan som
  # fråga; rubrik, kolumner och bas delas. Frågeraderna saknar värden, så de läggs in tillfälligt
  # för att kunna fylla nedåt.
  varden <- dplyr::bind_rows(varden, dplyr::mutate(underfragor, markor = TRUE)) |>
    dplyr::arrange(flik, tabell_nr, row, col) |>
    dplyr::group_by(flik, tabell_nr) |>
    tidyr::fill(underfraga, underfraga_rad, huvudfraga) |>
    dplyr::ungroup() |>
    dplyr::filter(is.na(markor)) |>
    dplyr::select(-markor)

  # Basstorlekar som egna kolumner i stället för egna rader. "Antal intervjuer" (variant B) är oviktat.
  basstorlek <- varden |>
    dplyr::filter(stringr::str_detect(rad, intern_soi_antal_monster)) |>
    dplyr::mutate(typ = dplyr::if_else(stringr::str_detect(rad, "(?<!o)viktade"), "n_viktat", "n_oviktat") |>
             factor(levels = c("n_viktat", "n_oviktat"))) |>
    # Ibland två Antal-block (alla, sedan de som svarat): det sista är basen
    dplyr::arrange(row) |>
    dplyr::select(flik, tabell_nr, col, typ, varde) |>
    tidyr::pivot_wider(names_from = typ, values_from = varde, names_expand = TRUE, values_fn = dplyr::last)

  varden |>
    dplyr::filter(!stringr::str_detect(rad, intern_soi_antal_monster)) |>
    dplyr::left_join(basstorlek, by = c("flik", "tabell_nr", "col")) |>
    dplyr::left_join(titlar, by = c("flik", "tabell_nr")) |>
    dplyr::arrange(flik, row, col) |>
    dplyr::mutate(
      # Tabellen saknar egen rubrik: delfrågan är frågan
      delfraga = dplyr::if_else(is.na(fraga) & is.na(huvudfraga), NA_character_,
                         stringr::str_remove(underfraga, intern_soi_variabel_monster)),
      fraga = dplyr::coalesce(huvudfraga, fraga, underfraga),
      tabell_nr = if (all(is.na(underfraga_rad))) tabell_nr else dplyr::consecutive_id(tabell_nr, underfraga_rad),
      .by = flik
    ) |>
    dplyr::mutate(
      matt = dplyr::if_else(stringr::str_starts(rad, "Genomsnitt"), "medelvarde", "andel"),
      signifikans = signifikans_farg[fargkod[local_format_id]] |> unname() |> tidyr::replace_na("ej_signifikant")
    ) |>
    # Kolumner där allt är 0 redovisas inte (för liten bas enligt tabellbeskrivningen)
    dplyr::group_by(flik, tabell_nr, col) |>
    dplyr::mutate(
      ej_redovisad = all(varde == 0),
      signifikans = dplyr::if_else(ej_redovisad, NA_character_, signifikans)
    ) |>
    dplyr::ungroup() |>
    intern_soi_dela_ut_kon() |>
    dplyr::arrange(flik, tabell_nr, row, col) |>
    dplyr::select(flik, tabell_nr, bas, fraga, delfraga, rad, kon, grupp, kolumn, varde, matt,
           signifikans, ej_redovisad, n_viktat, n_oviktat, rad_nr = row, kol_nr = col) |>
    # Nettorader är summeringar av andra svarsalternativ - exkludera dem vid summering
    dplyr::mutate(netto = stringr::str_starts(rad, "Netto"), .after = rad)
}

#' @noRd
intern_soi_las_korstabell <- function(fil) {
  celler <- tidyxl::xlsx_cells(fil) |>
    dplyr::filter(!is_blank, is.na(character) | stringr::str_squish(character) != "") |>
    dplyr::select(flik = sheet, row, col, data_type, character, numeric)

  # Kolumnrubrikerna står på raden med "TOTAL (andel)" i kolumn C, grupprubrikerna (KÖN:, ÅLDER:
  # ...) på raden ovanför
  huvud <- celler |>
    dplyr::filter(col == 3, stringr::str_detect(character, stringr::regex("^TOTAL.*\\(andel\\)", ignore_case = TRUE))) |>
    dplyr::slice_min(row, by = flik) |>
    dplyr::transmute(flik, huvud_rad = row)
  if (nrow(huvud) == 0) return(intern_soi_tom_tabellbilaga()[0, -(1:3)])
  celler <- dplyr::inner_join(celler, huvud, by = "flik")

  # Kolumn B är antal för totalen och hoppas över; andelen finns i kolumn C. Saknas grupprubrik
  # (Barnen 2019) är Pojke/Flicka ändå kön.
  kolumner <- celler |>
    dplyr::filter(row == huvud_rad, col >= 3) |>
    dplyr::select(flik, col, kolumn = character) |>
    dplyr::left_join(
      celler |>
        dplyr::filter(row == huvud_rad - 1, col >= 4, data_type == "character") |>
        dplyr::select(flik, col, grupp = character),
      by = c("flik", "col")
    ) |>
    dplyr::arrange(flik, col) |>
    dplyr::group_by(flik) |>
    tidyr::fill(grupp) |>
    dplyr::ungroup() |>
    dplyr::mutate(
      kolumn = dplyr::if_else(col == 3, "Totalt", kolumn),
      grupp = dplyr::case_when(
        col == 3 ~ NA_character_, # blir "Totalt"
        !is.na(grupp) ~ grupp,
        stringr::str_squish(kolumn) %in% intern_soi_kon_kolumner ~ "KÖN",
        .default = "UTAN RUBRIK"
      )
    ) |>
    intern_soi_stada_grupper(.by = "flik")

  # Radtyper i kolumn A under huvudet
  rader_med_tal <- celler |>
    dplyr::filter(row > huvud_rad, col >= 2, data_type == "numeric") |>
    dplyr::distinct(flik, row)
  rader <- celler |>
    dplyr::filter(row > huvud_rad, col == 1, data_type == "character") |>
    dplyr::transmute(flik, row, text = stringr::str_squish(character)) |>
    dplyr::left_join(dplyr::mutate(rader_med_tal, har_tal = TRUE), by = c("flik", "row")) |>
    dplyr::mutate(
      har_tal = tidyr::replace_na(har_tal, FALSE),
      typ = dplyr::case_when(
        stringr::str_detect(text, "^Bas: ?Nettobas") ~ "nettobas",
        stringr::str_starts(text, "Bas:") ~ "bas",
        stringr::str_starts(text, "Ej svar") ~ "ej_svar",
        # Summan av andelarna i flervalsfrågor
        stringr::str_starts(text, "Summa svar") ~ "summa",
        har_tal ~ "svar",
        # Avsnittsrubriker: "ALLMÄNT", "* DIGITALA VÅRDTJÄNSTER"
        stringr::str_starts(text, "\\*") | !stringr::str_detect(text, "[a-zåäö]") ~ "avsnitt",
        .default = "fraga"
      )
    ) |>
    dplyr::filter(typ != "avsnitt") |>
    dplyr::arrange(flik, row) |>
    # Ny tabell vid varje Bas-rad, och vid en fråga direkt efter svarsrader (då gäller samma bas
    # som i tabellen ovanför)
    dplyr::mutate(
      tabell_nr = cumsum(typ == "bas" | (typ == "fraga" & dplyr::lag(typ, default = "") == "svar")),
      .by = flik
    ) |>
    dplyr::filter(tabell_nr > 0)

  titlar <- rader |>
    dplyr::summarise(
      bas = stringr::str_squish(stringr::str_remove(dplyr::first(text[typ == "bas"]), "^Bas:")),
      fraga = stringr::str_remove(dplyr::first(text[typ == "fraga"]), intern_soi_variabel_monster),
      delfraga = if (sum(typ == "fraga") > 1) {
        stringr::str_c(stringr::str_remove(text[typ == "fraga"][-1], intern_soi_variabel_monster), collapse = " ")
      } else NA_character_,
      .by = c(flik, tabell_nr)
    ) |>
    # Tabeller utan egen Bas-rad ärver basen ovanför
    dplyr::group_by(flik) |>
    tidyr::fill(bas) |>
    dplyr::ungroup()

  # Antal som svarat per kolumn: Nettobas, annars Bas-raden. Ärvs på samma sätt som basen.
  bastal <- rader |>
    dplyr::filter(typ %in% c("bas", "nettobas")) |>
    dplyr::inner_join(dplyr::filter(celler, data_type == "numeric", col >= 3), by = c("flik", "row")) |>
    dplyr::arrange(row) |>
    dplyr::summarise(n_oviktat = dplyr::last(numeric), .by = c(flik, tabell_nr, col))
  bastal <- rader |>
    dplyr::distinct(flik, tabell_nr) |>
    dplyr::cross_join(dplyr::distinct(kolumner, col)) |>
    dplyr::left_join(bastal, by = c("flik", "tabell_nr", "col")) |>
    dplyr::arrange(flik, col, tabell_nr) |>
    dplyr::group_by(flik, col) |>
    tidyr::fill(n_oviktat) |>
    dplyr::ungroup()

  rader |>
    dplyr::filter(typ == "svar") |>
    dplyr::select(flik, tabell_nr, row, rad = text) |>
    dplyr::inner_join(dplyr::filter(celler, data_type == "numeric", col >= 3) |> dplyr::select(flik, row, col, varde = numeric),
               by = c("flik", "row")) |>
    dplyr::inner_join(kolumner, by = c("flik", "col")) |>
    dplyr::left_join(titlar, by = c("flik", "tabell_nr")) |>
    dplyr::left_join(bastal, by = c("flik", "tabell_nr", "col")) |>
    # Några tabeller är bara en sammanfattande rad ("Netto Minst någon gång (Musik/video ...)")
    # utan frågetext: raden är då frågan
    dplyr::mutate(fraga = dplyr::coalesce(fraga, stringr::str_remove(dplyr::first(rad), "^Netto\\s*")), .by = c(flik, tabell_nr)) |>
    dplyr::mutate(
      matt = dplyr::if_else(stringr::str_detect(rad, "^(Medelvärde|Genomsnitt)"), "medelvarde", "andel"),
      # Andelar redovisas som heltalsprocent
      varde = dplyr::if_else(matt == "andel", varde / 100, varde),
      signifikans = NA_character_,
      n_viktat = NA_real_
    ) |>
    dplyr::mutate(ej_redovisad = all(varde == 0), .by = c(flik, tabell_nr, col)) |>
    intern_soi_dela_ut_kon() |>
    dplyr::arrange(flik, tabell_nr, row, col) |>
    dplyr::select(flik, tabell_nr, bas, fraga, delfraga, rad, kon, grupp, kolumn, varde, matt,
           signifikans, ej_redovisad, n_viktat, n_oviktat, rad_nr = row, kol_nr = col) |>
    dplyr::mutate(netto = stringr::str_detect(rad, "^(Netto|Top box|Bottom box)"), .after = rad)
}

#' @noRd
intern_soi_las_publiceringstabell <- function(fil) {
  celler <- tidyxl::xlsx_cells(fil) |>
    dplyr::filter(!is_blank, is.na(character) | stringr::str_squish(character) != "") |>
    dplyr::select(flik = sheet, row, col, data_type, character, numeric)

  # Frågerader: "Q239 ; V46H * ; Använder internet"
  fragerader <- celler |>
    dplyr::filter(col == 2, stringr::str_detect(character, "^\\s*Q\\d+\\s*;"))
  if (nrow(fragerader) == 0) return(intern_soi_tom_tabellbilaga()[0, -(1:3)])
  forsta <- dplyr::summarise(fragerader, forsta_fraga = min(row), .by = flik)
  celler <- dplyr::inner_join(celler, forsta, by = "flik")

  # Huvudet: textrader ovanför första frågan med text från kolumn C och åt höger. Nivå 1 överst;
  # den nedersta nivån ger kolumnerna. De övre nivåernas rubriker gäller fram till nästa rubrik på
  # samma rad.
  huvud <- celler |>
    dplyr::filter(row < forsta_fraga, col >= 3, data_type == "character") |>
    dplyr::mutate(niva = dplyr::dense_rank(row), antal_nivaer = max(niva), .by = flik) |>
    dplyr::select(flik, niva, antal_nivaer, col, etikett = character) |>
    dplyr::mutate(etikett = stringr::str_squish(etikett))
  if (nrow(huvud) == 0) return(intern_soi_tom_tabellbilaga()[0, -(1:3)])

  kolumner <- huvud |>
    dplyr::filter(niva == antal_nivaer) |>
    dplyr::select(flik, antal_nivaer, col) |>
    dplyr::cross_join(tibble::tibble(niva = 1:10)) |>
    dplyr::filter(niva <= antal_nivaer) |>
    dplyr::full_join(dplyr::select(huvud, -antal_nivaer), by = c("flik", "niva", "col")) |>
    dplyr::arrange(flik, niva, col) |>
    dplyr::group_by(flik, niva) |>
    tidyr::fill(etikett) |>
    dplyr::ungroup() |>
    dplyr::filter(!is.na(antal_nivaer)) |>
    dplyr::summarise(
      overst = etikett[niva == 1],
      nederst = etikett[niva == dplyr::first(antal_nivaer)],
      # Ålder x kön: "12-15" / "Kön" / "Man"
      kon_niva = if (dplyr::first(antal_nivaer) >= 3) etikett[niva == dplyr::first(antal_nivaer) - 1] else NA_character_,
      over_kon = if (dplyr::first(antal_nivaer) >= 4) etikett[niva == dplyr::first(antal_nivaer) - 2] else NA_character_,
      .by = c(flik, col)
    ) |>
    dplyr::filter(nederst != "Antal") |> # antal för totalen; andelen finns i kolumnen bredvid
    dplyr::mutate(
      kapslat_kon = nederst %in% intern_soi_kon_kolumner & dplyr::coalesce(stringr::str_to_upper(kon_niva) == "KÖN", FALSE),
      kolumn = dplyr::case_when(
        nederst == "Procent" ~ "Totalt",
        kapslat_kon ~ dplyr::coalesce(over_kon, "Totalt"),
        .default = nederst
      ),
      grupp = dplyr::if_else(stringr::str_detect(overst, "^Total"), NA_character_, overst), # NA blir "Totalt"
      kon_kapslat = dplyr::if_else(kapslat_kon, nederst, NA_character_)
    ) |>
    dplyr::select(flik, col, grupp, kolumn, kon_kapslat) |>
    intern_soi_stada_grupper(.by = "flik") |>
    dplyr::mutate(kon_grupp = dplyr::coalesce(kon_kapslat, kon_grupp)) |>
    dplyr::select(-kon_kapslat) |>
    # E-handelsfliken 2016 saknar rubriken över åldersgrupperna
    dplyr::mutate(grupp = dplyr::if_else(grupp == "UTAN RUBRIK" & stringr::str_detect(kolumn, "^\\d{2}(-\\d{2}|\\+)"),
                           "ÅLDERSGRUPP ÅRET FÖRE UNDERSÖKNINGSTILLFÄLLET", grupp))

  # Radtyper i kolumn B från första frågan
  rader_med_tal <- celler |>
    dplyr::filter(row >= forsta_fraga, col >= 3, data_type == "numeric") |>
    dplyr::distinct(flik, row)
  rader <- celler |>
    dplyr::filter(row >= forsta_fraga, col == 2, data_type == "character") |>
    dplyr::transmute(flik, row, text = stringr::str_squish(character)) |>
    dplyr::left_join(dplyr::mutate(rader_med_tal, har_tal = TRUE), by = c("flik", "row")) |>
    dplyr::mutate(
      typ = dplyr::case_when(
        stringr::str_detect(text, "^Q\\d+\\s*;") ~ "fraga",
        text == "Bas" ~ "bas",
        text == "Summa" ~ "summa",
        text == "Öppet svar" ~ "oppet_svar", # antal, inte andelar
        dplyr::coalesce(har_tal, FALSE) ~ "svar",
        .default = "text"
      )
    ) |>
    dplyr::arrange(flik, row) |>
    dplyr::mutate(tabell_nr = cumsum(typ == "fraga"), .by = flik) |>
    # Rader efter Bas-raden är sammanfattningar av svarsalternativen
    dplyr::mutate(efter_bas = cumsum(typ == "bas") > 0, .by = c(flik, tabell_nr))

  titlar <- rader |>
    dplyr::summarise(
      fraga = text[typ == "fraga"][1] |> stringr::str_split_i("\\s*;\\s*", 3) |> stringr::str_squish(),
      # Text mellan frågan och svaren beskriver basen ("Andel av de som har sysselsättning")
      bas = if (any(typ == "text")) stringr::str_c(text[typ == "text"], collapse = " ") else NA_character_,
      .by = c(flik, tabell_nr)
    )

  # Antal per kolumn från Bas-raden. Totalens antal står i Antal-kolumnen, direkt till höger om Procent.
  bastal <- rader |>
    dplyr::filter(typ == "bas") |>
    dplyr::inner_join(dplyr::filter(celler, data_type == "numeric") |> dplyr::select(flik, row, col, n = numeric),
               by = c("flik", "row")) |>
    dplyr::select(flik, tabell_nr, col, n)
  procent_kol <- huvud |>
    dplyr::filter(niva == antal_nivaer, etikett == "Procent") |>
    dplyr::distinct(flik, col)
  bastal <- bastal |>
    dplyr::bind_rows(
      bastal |>
        dplyr::inner_join(dplyr::mutate(procent_kol, antal_kol = col + 1L), by = c("flik", "col" = "antal_kol")) |>
        dplyr::transmute(flik, tabell_nr, col = col.y, n)
    ) |>
    dplyr::summarise(n_oviktat = dplyr::first(n), .by = c(flik, tabell_nr, col))

  rader |>
    dplyr::filter(typ == "svar") |>
    dplyr::select(flik, tabell_nr, row, rad = text, efter_bas) |>
    dplyr::inner_join(dplyr::filter(celler, data_type == "numeric", col >= 3) |> dplyr::select(flik, row, col, varde = numeric),
               by = c("flik", "row")) |>
    dplyr::inner_join(kolumner, by = c("flik", "col")) |>
    dplyr::left_join(titlar, by = c("flik", "tabell_nr")) |>
    dplyr::left_join(bastal, by = c("flik", "tabell_nr", "col")) |>
    dplyr::mutate(matt = dplyr::if_else(stringr::str_detect(rad, "^(Medel|Genomsnitt)"), "medelvarde", "andel")) |>
    # Enstaka sammanfattningsrader redovisar antal i stället för andel
    dplyr::filter(!(matt == "andel" & max(varde) > 1), .by = c(flik, row)) |>
    dplyr::mutate(
      delfraga = NA_character_,
      signifikans = NA_character_,
      n_viktat = NA_real_
    ) |>
    dplyr::mutate(ej_redovisad = all(varde == 0), .by = c(flik, tabell_nr, col)) |>
    intern_soi_dela_ut_kon() |>
    dplyr::arrange(flik, tabell_nr, row, col) |>
    dplyr::mutate(netto = efter_bas | stringr::str_starts(rad, "Netto")) |>
    dplyr::select(flik, tabell_nr, bas, fraga, delfraga, rad, netto, kon, grupp, kolumn, varde, matt,
           signifikans, ej_redovisad, n_viktat, n_oviktat, rad_nr = row, kol_nr = col)
}

#' @noRd
intern_soi_las_portaltabell <- function(fil) {
  celler <- tidyxl::xlsx_cells(fil) |>
    dplyr::filter(!is_blank, is.na(character) | stringr::str_squish(character) != "") |>
    dplyr::select(flik = sheet, row, col, data_type, character, numeric)

  # Huvudraden har "Antal" i kolumn E och "Andel" i kolumn F
  huvud <- celler |>
    dplyr::filter(data_type == "character", (col == 5 & character == "Antal") | (col == 6 & character == "Andel")) |>
    dplyr::filter(dplyr::n() == 2, .by = c(flik, row)) |>
    dplyr::slice_min(row, by = flik, with_ties = FALSE) |>
    dplyr::transmute(flik, huvud_rad = row)
  if (nrow(huvud) == 0) return(intern_soi_tom_tabellbilaga()[0, -(1:3)])
  celler <- dplyr::inner_join(celler, huvud, by = "flik")

  kolumner <- celler |>
    dplyr::filter(row == huvud_rad, col >= 6, data_type == "character") |>
    dplyr::select(flik, col, kolumn = character) |>
    dplyr::left_join(
      celler |>
        dplyr::filter(row == huvud_rad - 1, col >= 7, data_type == "character") |>
        dplyr::select(flik, col, grupp = character),
      by = c("flik", "col")
    ) |>
    dplyr::arrange(flik, col) |>
    dplyr::group_by(flik) |>
    tidyr::fill(grupp) |>
    dplyr::ungroup() |>
    dplyr::mutate(
      kolumn = dplyr::if_else(col == 6, "Totalt", kolumn),
      grupp = dplyr::case_when(col == 6 ~ NA_character_, is.na(grupp) ~ "UTAN RUBRIK", .default = grupp)
    ) |>
    intern_soi_stada_grupper(.by = "flik")

  text_i <- \(k) celler |>
    dplyr::filter(row > huvud_rad, col == k, data_type == "character") |>
    dplyr::transmute(flik, row, text = stringr::str_squish(character))
  rader_med_tal <- celler |>
    dplyr::filter(row > huvud_rad, col >= 5, data_type == "numeric") |>
    dplyr::distinct(flik, row) |>
    dplyr::mutate(har_tal = TRUE)

  # En tabell börjar på raden med frågan (kolumn C) och första svaret
  rader <- text_i(4) |>
    dplyr::rename(rad = text) |>
    dplyr::left_join(dplyr::rename(text_i(3), fraga = text), by = c("flik", "row")) |>
    dplyr::left_join(dplyr::rename(text_i(2), kortnamn = text), by = c("flik", "row")) |>
    dplyr::left_join(rader_med_tal, by = c("flik", "row")) |>
    dplyr::filter(dplyr::coalesce(har_tal, FALSE)) |>
    dplyr::arrange(flik, row) |>
    dplyr::mutate(tabell_nr = cumsum(!is.na(fraga)), .by = flik) |>
    dplyr::filter(tabell_nr > 0) |>
    # Bas-raden heter "Bas" eller t.ex. "Bas (de som använder Youtube)"
    dplyr::mutate(ar_bas = stringr::str_detect(rad, "^Bas\\b")) |>
    dplyr::mutate(
      efter_bas = cumsum(ar_bas) > 0,
      fraga = dplyr::first(fraga),
      kortnamn = dplyr::first(kortnamn),
      bas = dplyr::first(stringr::str_match(rad[ar_bas], "^Bas \\((.*)\\)$")[, 2]),
      .by = c(flik, tabell_nr)
    )

  # Antal per kolumn från Bas-raden; totalens antal står i Antal-kolumnen (E)
  bastal <- rader |>
    dplyr::filter(ar_bas) |>
    dplyr::inner_join(dplyr::filter(celler, data_type == "numeric") |> dplyr::select(flik, row, col, n = numeric),
               by = c("flik", "row")) |>
    dplyr::mutate(col = dplyr::if_else(col == 5L, 6L, col)) |>
    dplyr::summarise(n_oviktat = dplyr::first(n), .by = c(flik, tabell_nr, col))

  rader |>
    dplyr::filter(!ar_bas) |>
    dplyr::inner_join(dplyr::filter(celler, data_type == "numeric", col >= 6) |> dplyr::select(flik, row, col, varde = numeric),
               by = c("flik", "row")) |>
    dplyr::inner_join(kolumner, by = c("flik", "col")) |>
    dplyr::left_join(bastal, by = c("flik", "tabell_nr", "col")) |>
    dplyr::mutate(matt = dplyr::if_else(stringr::str_detect(rad, "^(Medel|Genomsnitt)"), "medelvarde", "andel")) |>
    # Enstaka rader redovisar antal i stället för andel
    dplyr::filter(!(matt == "andel" & max(varde) > 1), .by = c(flik, row)) |>
    dplyr::mutate(
      delfraga = kortnamn,
      signifikans = NA_character_,
      n_viktat = NA_real_
    ) |>
    dplyr::mutate(ej_redovisad = all(varde == 0), .by = c(flik, tabell_nr, col)) |>
    intern_soi_dela_ut_kon() |>
    dplyr::arrange(flik, tabell_nr, row, col) |>
    dplyr::mutate(netto = efter_bas | stringr::str_starts(rad, "Netto")) |>
    dplyr::select(flik, tabell_nr, bas, fraga, delfraga, rad, netto, kon, grupp, kolumn, varde, matt,
           signifikans, ej_redovisad, n_viktat, n_oviktat, rad_nr = row, kol_nr = col)
}

#' @noRd
intern_soi_las_diagramunderlag <- function(fil) {
  celler <- tidyxl::xlsx_cells(fil) |>
    dplyr::filter(!is_blank, is.na(character) | stringr::str_squish(character) != "") |>
    dplyr::transmute(flik = sheet, row, col, data_type,
              text = dplyr::if_else(data_type == "character", stringr::str_squish(character), as.character(numeric)),
              numeric)

  las_flik <- function(c, flik) {
    tal <- dplyr::filter(c, data_type == "numeric")
    etiketter <- dplyr::filter(c, data_type == "character")
    # Datarader: rader med en etikett till vänster om minst ett tal
    datarader <- tal |>
      dplyr::inner_join(etiketter, by = "row", suffix = c("", "_etikett"), relationship = "many-to-many") |>
      dplyr::filter(col_etikett < col) |>
      dplyr::distinct(row)
    if (nrow(datarader) == 0) return(NULL)
    forsta <- min(datarader$row)
    # Värdekolumner: där talen står i dataraderna, till höger om alla etiketter
    data <- dplyr::semi_join(c, datarader, by = "row")
    forsta_vardekol <- data |>
      dplyr::filter(data_type == "numeric") |>
      dplyr::filter(!col %in% data$col[data$data_type == "character"]) |>
      dplyr::pull(col) |>
      min()
    if (!is.finite(forsta_vardekol)) return(NULL)

    # Kolumnrubrik: närmaste rad ovanför datat med flera olika rubriker (hoppar över "Column
    # Total N %") eller den enda rubriken
    kandidater <- c |>
      dplyr::filter(row < forsta, col >= forsta_vardekol) |>
      dplyr::summarise(olika = dplyr::n_distinct(text), antal = dplyr::n(), .by = row) |>
      dplyr::arrange(dplyr::desc(row))
    rubrikrad <- kandidater |> dplyr::filter(olika > 1 | antal == 1) |> dplyr::slice(1) |> dplyr::pull(row)
    if (length(rubrikrad) > 0) {
      kolumner <- c |>
        dplyr::filter(row == rubrikrad, col >= forsta_vardekol) |>
        dplyr::select(col, kolumn = text)
    } else {
      # En enda värdekolumn utan rubrik
      rubrikrad <- forsta
      kolumner <- tibble::tibble(col = unique(data$col[data$col >= forsta_vardekol]), kolumn = "Totalt")
    }
    ar_kolumner <- all(stringr::str_detect(kolumner$kolumn, "^(19|20)\\d{2}$"))

    # Rubrik: text ovanför kolumnrubriken, till vänster om värdena
    titel <- c |>
      dplyr::filter(row < rubrikrad, col < forsta_vardekol, data_type == "character") |>
      dplyr::arrange(row, col) |>
      dplyr::pull(text)
    # Diagramunderlag med ett metadatahuvud ("Nummer", "Rubrik", "Beskrivning", "Skala" i kolumn 1
    # och värdet bredvid, t.ex. Eleverna och internet 2014): frågan är Rubrik-värdet, inte
    # alla huvudets celler hopklistrade.
    rubrik_cell <- c |> dplyr::filter(col <= 2, text == "Rubrik") |> dplyr::slice(1)
    if (nrow(rubrik_cell) > 0) {
      rubrik_text <- c |>
        dplyr::filter(row == rubrik_cell$row, col > rubrik_cell$col, data_type == "character") |>
        dplyr::arrange(col) |>
        dplyr::pull(text)
      if (length(rubrik_text) > 0) titel <- rubrik_text[1]
    }

    # Etiketter fylls nedåt (t.ex. generation, fråga), den högra är raden
    etikettkol <- sort(unique(etiketter$col[etiketter$row %in% datarader$row & etiketter$col < forsta_vardekol]))
    if (length(etikettkol) == 0) return(NULL)
    rader <- tibble::tibble(row = sort(unique(datarader$row))) |>
      dplyr::cross_join(tibble::tibble(col = etikettkol)) |>
      dplyr::left_join(dplyr::select(etiketter, row, col, text), by = c("row", "col")) |>
      dplyr::arrange(col, row) |>
      dplyr::group_by(col) |>
      tidyr::fill(text) |>
      dplyr::ungroup() |>
      dplyr::filter(!is.na(text))
    konstanta <- rader |> dplyr::filter(dplyr::n_distinct(text) == 1, .by = col) |> dplyr::distinct(text) |> dplyr::pull(text)
    fraga <- if (length(titel) > 0) stringr::str_c(titel, collapse = " ") else
      if (length(konstanta) > 0) konstanta[which.max(stringr::str_length(konstanta))] else flik
    radtext <- rader |>
      dplyr::filter(!text %in% konstanta | col == max(etikettkol)) |>
      dplyr::arrange(row, col) |>
      dplyr::summarise(
        rad = dplyr::last(text),
        delfraga = if (dplyr::n() > 1) stringr::str_c(utils::head(text, -1), collapse = " – ") else NA_character_,
        .by = row
      )

    tal |>
      dplyr::filter(row %in% datarader$row) |>
      dplyr::inner_join(kolumner, by = "col") |>
      dplyr::inner_join(radtext, by = "row") |>
      dplyr::transmute(
        flik, tabell_nr = 1L, bas = NA_character_, fraga, delfraga, rad,
        netto = FALSE,
        kon = dplyr::case_when(
          rad %in% c("Man", "Män", "Pojkar", "Pojke") ~ "Man",
          rad %in% c("Kvinna", "Kvinnor", "Flickor", "Flicka") ~ "Kvinna",
          .default = "Totalt"
        ),
        grupp = if (ar_kolumner) "ÅR" else "UTAN RUBRIK",
        kolumn, varde = numeric,
        matt = if (all(numeric <= 1)) "andel" else "antal_eller_varde",
        signifikans = NA_character_, ej_redovisad = FALSE,
        n_viktat = NA_real_, n_oviktat = NA_real_, rad_nr = row, kol_nr = col
      )
  }

  celler |>
    dplyr::group_by(flik) |>
    dplyr::group_map(\(c, nyckel) {
      # Flera tabeller i samma flik (under varandra och/eller bredvid varandra) läses var för sig
      block <- intern_soi_dela_diagramblock(c)
      purrr::imap(block, \(b, i) {
        d <- las_flik(b, nyckel$flik)
        if (!is.null(d) && nrow(d) > 0) d$tabell_nr <- as.integer(i)
        d
      }) |> purrr::list_rbind()
    }) |>
    purrr::list_rbind()
}

# Delar en flik med flera diagram. Varje diagram börjar med en rad där "Nummer" står i kolumn 1-2
# (Eleverna och internet 2014); tabeller bredvid varandra har sitt nummer i varsin kolumn på samma
# rad. Etikettkolumnerna till vänster delas av tabellerna bredvid varandra. Flikar utan
# "Nummer"-rad lämnas som ett enda block. Y-led: blocket går till nästa Nummer-rad.
#' @noRd
intern_soi_dela_diagramblock <- function(c) {
  nr <- c |> dplyr::filter(col <= 2, text == "Nummer") |> dplyr::arrange(row)
  if (nrow(nr) == 0) return(list(c))
  gransrader <- c(nr$row, Inf)
  purrr::imap(nr$row, \(startrad, i) {
    b <- dplyr::filter(c, row >= startrad, row < gransrader[i + 1])
    forsta_cell <- nr[i, ]
    startkol <- b |>
      dplyr::filter(row == startrad, col > forsta_cell$col) |>
      dplyr::pull(col) |>
      sort()
    if (length(startkol) <= 1) return(list(b))
    etikettkol_max <- startkol[1] - 1L
    purrr::imap(startkol, \(k, j) {
      slut <- if (j < length(startkol)) startkol[j + 1] - 1L else Inf
      dplyr::filter(b, col <= etikettkol_max | (col >= k & col <= slut))
    })
  }) |>
    purrr::list_flatten()
}

#' @noRd
intern_soi_las_tabeller_2015 <- function(fil) {
  celler <- tidyxl::xlsx_cells(fil) |>
    dplyr::filter(!is_blank, is.na(character) | stringr::str_squish(character) != "") |>
    dplyr::select(flik = sheet, row, col, data_type, character, numeric)

  # Flikar med "Total"/"Alla" i C2 och grupper på rad 1
  flikar <- celler |>
    dplyr::filter(row == 2, col == 3, character %in% c("Total", "Alla")) |>
    dplyr::pull(flik)
  if (length(flikar) == 0) return(intern_soi_tom_tabellbilaga()[0, -(1:3)])
  celler <- dplyr::filter(celler, flik %in% flikar)

  kolumner <- celler |>
    dplyr::filter(row == 2, col >= 3, data_type == "character") |>
    dplyr::select(flik, col, kolumn = character) |>
    dplyr::left_join(
      celler |> dplyr::filter(row == 1, col >= 3, data_type == "character") |> dplyr::select(flik, col, grupp = character),
      by = c("flik", "col")
    ) |>
    dplyr::arrange(flik, col) |>
    dplyr::group_by(flik) |>
    tidyr::fill(grupp) |>
    dplyr::ungroup() |>
    dplyr::mutate(
      kolumn = stringr::str_squish(kolumn),
      grupp = dplyr::case_when(col == 3 ~ NA_character_, stringr::str_squish(kolumn) %in% intern_soi_kon_kolumner ~ "KÖN", .default = grupp),
      kolumn = dplyr::if_else(col == 3, "Totalt", kolumn)
    ) |>
    intern_soi_stada_grupper(.by = "flik")

  # Flikens gemensamma bas och frågeställning i A1
  flikinfo <- celler |>
    dplyr::filter(row == 1, col == 1, data_type == "character") |>
    dplyr::mutate(character = stringr::str_squish(character)) |>
    dplyr::transmute(
      flik,
      flikbas = stringr::str_match(character, "(?i)^Bas(?:en är|:)?\\s*(.*?)(?:\\s+om inget annat anges.*)?$")[, 2],
      fragestallning = stringr::str_match(character, "(?i)Frågeställning(?:en)?(?: är)?:?\\s*(.*)$")[, 2] |>
        stringr::str_remove("[\\s.…]+$") |> stringr::str_squish(),
      flikbas = dplyr::if_else(is.na(fragestallning), flikbas, stringr::str_remove(flikbas, "(?i)[!.]?\\s*Frågeställning.*$")) |>
        stringr::str_remove("[!.]\\s*$") |> stringr::str_squish()
    )

  fragetext <- celler |>
    dplyr::filter(row >= 3, col == 1, data_type == "character") |>
    dplyr::transmute(flik, row, text = stringr::str_squish(character))
  rader <- celler |>
    dplyr::filter(row >= 3, col == 2, data_type == "character") |>
    dplyr::transmute(flik, row, rad = stringr::str_squish(character)) |>
    dplyr::left_join(fragetext, by = c("flik", "row")) |>
    dplyr::arrange(flik, row) |>
    dplyr::mutate(tabell_nr = cumsum(!is.na(text)), .by = flik) |>
    dplyr::filter(tabell_nr > 0) |>
    dplyr::mutate(text = dplyr::first(text), .by = c(flik, tabell_nr)) |>
    dplyr::left_join(flikinfo, by = "flik") |>
    dplyr::mutate(
      egen_bas = stringr::str_match(text, "\\s*Bas:\\s*(.*)$")[, 2],
      text = stringr::str_remove(text, "\\s*Bas:.*$"),
      bas = dplyr::coalesce(egen_bas, flikbas),
      # Med gemensam frågeställning är texten i A ett påstående ("att betala räkningar") - utom
      # när den är en egen fråga
      ar_pastaende = !is.na(fragestallning) & !stringr::str_detect(text, "\\?$") &
        !stringr::str_detect(text, "^(\\S+ du|Hur|Vilk|Vad|Finns) "), # "Har du ...", "Prenumererar du ..."
      fraga = dplyr::if_else(ar_pastaende, fragestallning, text),
      delfraga = dplyr::if_else(ar_pastaende, text, NA_character_)
    ) |>
    # "Total" är summan (1) av svarsalternativen
    dplyr::filter(rad != "Total")

  rader |>
    dplyr::inner_join(dplyr::filter(celler, data_type == "numeric", col >= 3) |> dplyr::select(flik, row, col, varde = numeric),
               by = c("flik", "row")) |>
    dplyr::inner_join(kolumner, by = c("flik", "col")) |>
    dplyr::mutate(
      matt = dplyr::if_else(stringr::str_detect(rad, "^(Medel|Genomsnitt)"), "medelvarde", "andel"),
      signifikans = NA_character_,
      n_viktat = NA_real_,
      n_oviktat = NA_real_
    ) |>
    dplyr::mutate(ej_redovisad = all(varde == 0), .by = c(flik, tabell_nr, col)) |>
    intern_soi_dela_ut_kon() |>
    dplyr::arrange(flik, tabell_nr, row, col) |>
    dplyr::mutate(netto = stringr::str_starts(rad, "Netto")) |>
    dplyr::select(flik, tabell_nr, bas, fraga, delfraga, rad, netto, kon, grupp, kolumn, varde, matt,
           signifikans, ej_redovisad, n_viktat, n_oviktat, rad_nr = row, kol_nr = col)
}

# ---- Läser och binder ihop flera år/rapporter enligt manifestet ----

# `ar_vekt`: heltalsvektor med de år som ska läsas (redan tolkad av intern_soi_tolka_ar()).
# `rapport`: "karna" eller "alla" - styr vilka rader i manifestet som används för de valda åren.
#' @noRd
intern_soi_las_flera_ar <- function(ar_vekt, rapport, mapp, ladda_ner_igen, kontrollera_uppdatering = TRUE) {
  manifest <- intern_soi_manifest()
  valda <- manifest[manifest$ar %in% ar_vekt & (if (identical(rapport, "karna")) manifest$karna else TRUE), ]
  if (nrow(valda) == 0) {
    stop("Hittar ingen tabellbilaga för de angivna åren (", paste(ar_vekt, collapse = ", "), ").", call. = FALSE)
  }

  dir.create(mapp, showWarnings = FALSE, recursive = TRUE)
  varningar <- character()

  resultat <- purrr::pmap(valda, function(ar, karna, rapport, filnamn, url, uppstallning) {
    fil <- intern_soi_ladda_ner_manifestfil(url, filnamn, mapp, ladda_ner_igen, kontrollera_uppdatering)
    if (is.na(fil)) {
      varningar <<- c(varningar, paste0(filnamn, ": kunde inte laddas ner (varken original eller Wayback Machine)"))
      return(intern_soi_tom_tabellbilaga())
    }
    withCallingHandlers(
      intern_soi_las_tabellbilaga(fil, rapport = rapport, ar = ar, uppstallning = uppstallning),
      warning = function(w) {
        varningar <<- c(varningar, conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    )
  })

  if (length(varningar) > 0) {
    warning("Vissa filer hoppades över:\n", paste(varningar, collapse = "\n"), call. = FALSE)
  }

  purrr::list_rbind(resultat)
}

# ---- Skolbarnen och internet 2018 ----

# Uppställning: rad 1 anger grupperingen ("Elevålder 2018"), en rad med åldersgrupper (Mellanstadiet,
# Högstadiet, Gymnasiet, Total) som gäller tre kolumner var (Pojkar, Flickor, Total), frågan i
# kolumn 1 (bara på frågans första rad) och svarsalternativet i kolumn 2. Värdena är andelar. Tomma
# celler är 0 (andelarna summerar annars inte till 1). Bara fliken "Allmänt" har en "Antal"-rad med
# antal intervjuade; den gäller alla flikar eftersom kolumnerna är desamma.
#' @noRd
intern_soi_las_skolbarn <- function(fil) {
  tom <- intern_soi_tom_tabellbilaga()[0, -(1:3)]
  celler <- tidyxl::xlsx_cells(fil) |>
    dplyr::select(flik = sheet, row, col, data_type, character, numeric) |>
    dplyr::mutate(text = dplyr::if_else(data_type == "character", stringr::str_squish(character), NA_character_))

  # Könsrad: "Pojkar" i kolumn 3 och "Flickor" i kolumn 4
  konrader <- celler |>
    dplyr::filter(col == 3, text %in% c("Pojkar", "Pojke")) |>
    dplyr::inner_join(
      celler |> dplyr::filter(col == 4, text %in% c("Flickor", "Flicka")) |> dplyr::select(flik, row),
      by = c("flik", "row")
    ) |>
    dplyr::slice_min(row, n = 1, by = flik) |>
    dplyr::select(flik, konrad = row)
  if (nrow(konrader) == 0) return(tom)

  las_flik <- function(flik, konrad) {
    c <- dplyr::filter(celler, .data$flik == .env$flik)
    kolumner <- c |> dplyr::filter(row == konrad, col >= 3, !is.na(text)) |> dplyr::select(col, kon_text = text)

    # Åldersraden: närmaste rad ovanför könsraden med flera olika rubriker (rader med samma rubrik
    # i alla kolumner, t.ex. "Är du man eller kvinna?", hoppas över)
    kand <- c |>
      dplyr::filter(row < konrad, col >= 3, !is.na(text), text != "") |>
      dplyr::summarise(olika = dplyr::n_distinct(text), .by = row) |>
      dplyr::filter(olika > 1) |>
      dplyr::slice_max(row, n = 1)
    if (nrow(kand) == 0) return(NULL)
    alder <- c |>
      dplyr::filter(row == kand$row, col >= 3, !is.na(text), text != "") |>
      dplyr::arrange(col) |>
      dplyr::select(alder_col = col, alder = text)
    kolumner <- kolumner |>
      dplyr::mutate(alder_col = max_mindre_eller_lika(col, alder$alder_col)) |>
      dplyr::left_join(alder, by = "alder_col")

    gruppnamn <- c |>
      dplyr::filter(row < kand$row, col >= 3, !is.na(text), text != "") |>
      dplyr::arrange(row, col) |>
      dplyr::pull(text)
    grupp <- if (length(gruppnamn) > 0) {
      gruppnamn[1] |> stringr::str_remove("\\s*(19|20)\\d{2}$") |> stringr::str_to_upper()
    } else "UTAN RUBRIK"

    data <- c |> dplyr::filter(row > konrad)
    # Rader med frågetext i kolumn 1 och/eller svar i kolumn 2
    rad_info <- data |>
      dplyr::filter(col <= 2, !is.na(text), text != "") |>
      dplyr::select(row, col, text) |>
      tidyr::pivot_wider(names_from = col, values_from = text, names_prefix = "k", values_fn = dplyr::first)
    if (!"k1" %in% names(rad_info)) rad_info$k1 <- NA_character_
    if (!"k2" %in% names(rad_info)) rad_info$k2 <- NA_character_
    rad_info <- rad_info |>
      dplyr::arrange(row) |>
      tidyr::fill(k1) |>
      # "Antal"-raden är ingen fråga (och saknar svarsalternativ)
      dplyr::filter(!is.na(k2)) |>
      dplyr::mutate(tabell_nr = cumsum(is.na(dplyr::lag(k1)) | k1 != dplyr::lag(k1)))

    varden <- data |>
      dplyr::filter(col >= 3, row %in% rad_info$row, col %in% kolumner$col) |>
      dplyr::mutate(varde = dplyr::if_else(data_type == "numeric", numeric, 0)) |>
      dplyr::select(row, col, varde)
    # Tomma celler finns inte alltid med som celler - fyll ut med 0
    rutnat <- tidyr::expand_grid(row = rad_info$row, col = kolumner$col) |>
      dplyr::left_join(varden, by = c("row", "col")) |>
      dplyr::mutate(varde = dplyr::coalesce(varde, 0))

    rutnat |>
      dplyr::inner_join(rad_info, by = "row") |>
      dplyr::inner_join(kolumner, by = "col") |>
      dplyr::transmute(
        flik, tabell_nr = as.integer(tabell_nr), bas = NA_character_, fraga = k1,
        delfraga = NA_character_, rad = k2, netto = FALSE,
        kon = dplyr::case_when(
          kon_text %in% c("Pojkar", "Pojke") ~ "Man",
          kon_text %in% c("Flickor", "Flicka") ~ "Kvinna",
          .default = "Totalt"
        ),
        totalt_alder = stringr::str_detect(alder, "^(Total|Ungdomar 11-19)"),
        grupp = dplyr::if_else(totalt_alder, "Totalt", .env$grupp),
        kolumn = dplyr::if_else(totalt_alder, "Totalt", alder),
        varde, matt = "andel", signifikans = NA_character_, ej_redovisad = FALSE,
        n_viktat = NA_real_, n_oviktat = NA_real_, rad_nr = row, kol_nr = col
      ) |>
      dplyr::select(-totalt_alder)
  }

  d <- purrr::map2(konrader$flik, konrader$konrad, las_flik) |> purrr::list_rbind()
  if (nrow(d) == 0) return(tom)

  # Antal intervjuade (oviktade) per kolumn, från "Antal"-raden (finns bara i en flik)
  antal <- celler |>
    dplyr::filter(col == 1, text == "Antal") |>
    dplyr::slice(1)
  if (nrow(antal) > 0) {
    n_per_kol <- celler |>
      dplyr::filter(flik == antal$flik, row == antal$row, col >= 3, data_type == "numeric") |>
      dplyr::select(kol_nr = col, n = numeric)
    d <- d |>
      dplyr::left_join(n_per_kol, by = "kol_nr") |>
      dplyr::mutate(n_oviktat = n, .keep = "unused")
  }
  dplyr::arrange(d, flik, tabell_nr, rad_nr, kol_nr)
}

# Största startkolumn som är <= varje kolumn (för rubriker som gäller flera kolumner)
#' @noRd
max_mindre_eller_lika <- function(kol, starter) {
  vapply(kol, function(k) {
    s <- starter[starter <= k]
    if (length(s) == 0) NA_real_ else max(s)
  }, numeric(1))
}
