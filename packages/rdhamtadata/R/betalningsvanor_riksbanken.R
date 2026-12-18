# Riksbankens "Svenska folkets betalningsvanor" (sifferunderlag), alla tillgängliga år i ett gemensamt
# tidy-dataset. Filerna finns i tre format som alla tolkas:
#   A) "Tabeller"-format (2022 och 2025): ett block per fråga, raden "Antal intervjuer" i kolumn 2
#   B) SPSS-format (2018, 2020): en flik per redovisningsvariabel, kolumnpar Antal/Procent (2020 bara Procent)
#   C) Korstabell med Count/% i en enda flik (2023)

#' Hämta Svenska folkets betalningsvanor (Riksbanken)
#'
#' Hämtar Riksbankens undersökning *Svenska folkets betalningsvanor*: sifferunderlagen (Excel) för alla
#' undersökningsår som finns på Riksbankens sida, och slår ihop dem till ett långt dataset med en rad per
#' fråga, svarsalternativ och redovisningsgrupp (t.ex. kön, ålder).
#'
#' **Källa:** Sveriges riksbank, *Svenska folkets betalningsvanor* (undersökning av hur människor i
#' Sverige betalar; sifferunderlag per år), <https://www.riksbank.se/sv/statistik/betalningsvanor/>.
#' Excelfilerna laddas ner från sidan; hittas inte länkarna används en inbyggd reservlista. Citera
#' Riksbanken och undersökningsåret.
#'
#' **Undersökningsår och format:** filerna har olika struktur över åren. Funktionen tolkar 2018 och 2020
#' (SPSS-format, kolumnen `format` = `"B"`), 2022 och 2025 (`"A"`) samt 2023 (korstabell med viktade antal
#' och andelar, `"C"`). Frågornas ordalydelse och urvalet av redovisningsgrupper skiljer mellan åren, så
#' jämför år på `fraga` och `svar` med försiktighet. Nya års filer fungerar bara om de följer något av
#' formaten; annars kommer varningen "inga rader tolkades". Fliken "Tidsjämförelse" (2018) hoppas över.
#'
#' **Glesbygdsunderlaget 2018:** Riksbanken publicerar även ett eget underlag för 2018 med glesbygd
#' (`...-2018-glesbygd.xlsx`), med egna urval och därmed andra värden än huvudunderlaget. Det får
#' `underlag = "glesbygd"` (övriga `"ordinarie"`). Summera inte över underlag, utan välj det som
#' efterfrågas, t.ex. `dplyr::filter(underlag == "ordinarie")`.
#'
#' **Bas och antal:** i format A och C är `bas` antalet intervjuer (obetydligt viktat) och `viktad_bas` det
#' viktade antalet; `antal` är det viktade antalet svarande i format C (annars saknas det i format A).
#' Ett streck (`-`) i 2020 års filer betyder att ingen svarat och blir `NA`.
#'
#' @param ar Vilka undersökningsår som ska hämtas, t.ex. `c(2022, 2025)`. `NULL` = alla som finns.
#' @param mapp Mapp där Excelfilerna sparas. Standard är en temporär mapp.
#' @param ladda_ner_igen `TRUE` (standard) laddar ner filerna på nytt; `FALSE` använder filer som redan
#'   finns i `mapp`.
#' @param returnera_ra `TRUE` returnerar rådata, en rad per Excel-cell (`ar`, `flik_nr`, `flik`, `rad`,
#'   `kolumn`, `cell`), t.ex. för att undersöka ett nytt filformat.
#' @param hoppa_over_flikar Reguljärt uttryck för flikar som inte innehåller data och hoppas över.
#' @param sida_url Sidan där filerna länkas.
#' @param visa_meddelanden `TRUE` skriver ut meddelanden i konsolen om nedladdning och format. Standard `FALSE` (tyst). Varningar visas alltid.
#'
#' @return En tibble med kolumnerna `ar`, `underlag`, `flik`, `format` (`"A"`, `"B"` eller `"C"`), `fraga_id`
#'   (bara format A), `fraga`, `svar`, `gruppvariabel`, `grupp`, `andel` (procent, 0-100), `antal` (antal
#'   svarande, format B och C), `bas` (antal intervjuer i format A och C, antal svarande på frågan i format B;
#'   saknas i 2020) och `viktad_bas` (format A och C). Med `returnera_ra = TRUE` i stället rådatat (med
#'   `ar`, `underlag`, `flik_nr`, `flik`, `rad`, `kolumn`, `cell`).
#' @examples
#' \dontrun{
#' betalningsvanor <- hamta_betalningsvanor_riksbanken()
#' hamta_betalningsvanor_riksbanken(ar = c(2022, 2025), mapp = "betalningsvanor_filer")
#' }
#' @export
hamta_betalningsvanor_riksbanken <- function(
    ar = NULL,
    mapp = file.path(tempdir(), "betalningsvanor"),
    ladda_ner_igen = TRUE,
    returnera_ra = FALSE,
    hoppa_over_flikar = "innehåll|förklaring|tidsjämförelse",
    sida_url = "https://www.riksbank.se/sv/statistik/betalningsvanor/",
    visa_meddelanden = FALSE
) {
  filer <- betalningsvanor_hitta_filer(sida_url, tyst = !visa_meddelanden)

  if (!is.null(ar)) {
    saknas <- setdiff(ar, filer$ar)
    if (length(saknas) > 0) warning("Hittade inga filer för år: ", paste(saknas, collapse = ", "), call. = FALSE)
    valda_ar <- ar
    filer <- dplyr::filter(filer, .data$ar %in% valda_ar)
  }
  if (nrow(filer) == 0) stop("Inga filer att hämta.", call. = FALSE)

  dir.create(mapp, showWarnings = FALSE, recursive = TRUE)
  filer$sokvag <- file.path(mapp, basename(filer$url))

  purrr::walk2(filer$url, filer$sokvag, \(url, sokvag) {
    if (!ladda_ner_igen && file.exists(sokvag)) return(invisible())
    httr2::request(url) |>
      httr2::req_timeout(120) |>
      httr2::req_perform(path = sokvag)
    if (visa_meddelanden) message("Nedladdad: ", basename(sokvag))
  })

  ra <- betalningsvanor_las_ra(filer)
  if (returnera_ra) return(ra)

  betalningsvanor_tolka(ra, hoppa_over_flikar = hoppa_over_flikar, tyst = !visa_meddelanden)
}

# ---- Hitta och läsa filer ----

#' @noRd
betalningsvanor_reserv_urler <- c(
  "/globalassets/media/statistik/betalningsstatistik/2025/sifferunderlag-svenska-folkets-betalningsvanor-2025.xlsx",
  "/globalassets/media/statistik/betalningsstatistik/2023/sifferunderlag-svenska-folkets-betalningsvanor-2023.xlsx",
  "/globalassets/media/statistik/betalningsstatistik/2022/sifferunderlag-svenska-folkets-betalningsvanor-2022.xlsx",
  "/globalassets/media/statistik/betalningsstatistik/2020/sifferunderlag-svenska-folkets-betalningsvanor-2020.xls",
  "/globalassets/media/statistik/betalningsstatistik/2018/sifferunderlag-svenska-folkets-betalningsvanor-2018-glesbygd.xlsx",
  "/globalassets/media/statistik/betalningsstatistik/2018/svenska-folkets-betalningsvanor-2018.xlsx"
)

# Hämtar sidans HTML som text (egen funktion så att den kan ersättas i tester)
#' @noRd
betalningsvanor_hamta_sida <- function(sida_url) {
  httr2::request(sida_url) |>
    httr2::req_timeout(60) |>
    httr2::req_perform() |>
    httr2::resp_body_string()
}

# Hittar fillänkarna (en per år) på Riksbankens sida. Går det inte (sidan nere eller ändrad) används en
# reservlista med kända länkar.
#' @noRd
betalningsvanor_hitta_filer <- function(sida_url, tyst = FALSE) {
  bas_url <- stringr::str_extract(sida_url, "^https?://[^/]+")

  html <- tryCatch(betalningsvanor_hamta_sida(sida_url), error = function(e) NULL)

  urler <- if (is.null(html)) {
    warning("Kunde inte läsa ", sida_url, " - använder reservlistan", call. = FALSE)
    betalningsvanor_reserv_urler
  } else {
    lankar <- html |>
      rvest::read_html() |>
      rvest::html_elements("a") |>
      rvest::html_attr("href") |>
      stringr::str_subset("svenska-folkets-betalningsvanor-\\d{4}(-[a-z]+)?\\.xlsx?$") |>
      unique()

    if (length(lankar) == 0) {
      warning("Hittade inga fillänkar på sidan - använder reservlistan", call. = FALSE)
      betalningsvanor_reserv_urler
    } else lankar
  }

  urler <- purrr::map_chr(urler, \(u) if (stringr::str_starts(u, "http")) u else paste0(bas_url, u))

  tibble::tibble(
    url = urler,
    ar = as.integer(stringr::str_extract(urler, "(?<=-)\\d{4}(?=(-[a-z]+)?\\.xlsx?$)")),
    # filer med tillägg efter årtalet (t.ex. "-glesbygd") är egna underlag och får det som underlag
    underlag = dplyr::coalesce(stringr::str_extract(urler, "(?<=\\d{4}-)[a-z]+(?=\\.xlsx?$)"), "ordinarie")
  ) |>
    dplyr::arrange(.data$ar, .data$underlag)
}

#' @noRd
betalningsvanor_las_flik_ra <- function(sokvag, flik) {
  readxl::read_excel(sokvag, sheet = flik, col_names = FALSE, col_types = "text",
                     .name_repair = "minimal") |>
    purrr::set_names(\(x) as.character(seq_along(x))) |>
    dplyr::mutate(rad = dplyr::row_number()) |>
    tidyr::pivot_longer(-"rad", names_to = "kolumn", values_to = "cell",
                        names_transform = as.integer, values_drop_na = TRUE)
}

#' @noRd
betalningsvanor_las_ra <- function(filer) {
  filer |>
    dplyr::mutate(flik = purrr::map(.data$sokvag, readxl::excel_sheets)) |>
    tidyr::unnest("flik") |>
    dplyr::mutate(flik_nr = dplyr::row_number(), .by = c("ar", "underlag")) |>
    dplyr::mutate(celler = purrr::map2(.data$sokvag, .data$flik, betalningsvanor_las_flik_ra)) |>
    tidyr::unnest("celler") |>
    dplyr::select("ar", "underlag", "flik_nr", "flik", "rad", "kolumn", "cell")
}

# ---- Tolkning ----

#' @noRd
betalningsvanor_till_tal <- function(x) suppressWarnings(as.numeric(stringr::str_replace(x, ",", ".")))

#' @noRd
betalningsvanor_stada_text <- function(x) {
  x |>
    stringr::str_replace_all("\u0096", "\u2013") |>   # Windows-1252-tankstreck som blivit fel
    stringr::str_squish()
}

#' @noRd
betalningsvanor_hamta_rad <- function(varden, valj_rad, namn) {
  varden |>
    dplyr::filter(.data$rad == valj_rad) |>
    dplyr::select("kolumn", "cell") |>
    stats::setNames(c("kolumn", namn))
}

#' @noRd
betalningsvanor_tolka <- function(ra, hoppa_over_flikar, tyst = FALSE) {
  ra |>
    dplyr::filter(!stringr::str_detect(tolower(.data$flik), hoppa_over_flikar)) |>
    dplyr::mutate(cell = betalningsvanor_stada_text(.data$cell)) |>
    tidyr::nest(celler = c("rad", "kolumn", "cell")) |>
    purrr::pmap(\(ar, underlag, flik_nr, flik, celler) betalningsvanor_tolka_flik(celler, ar, flik, tyst, underlag)) |>
    purrr::list_rbind() |>
    dplyr::mutate(dplyr::across(c("fraga", "svar", "gruppvariabel", "grupp"), betalningsvanor_stada_text))
}

#' @noRd
betalningsvanor_tolka_flik <- function(celler, ar, flik, tyst = FALSE, underlag = "ordinarie") {
  # Format C (2023): rubrikraden har "Count" och "%" i kolumnerna från och med den tredje.
  # Format A känns igen på raden "Antal intervjuer" i kolumn 2 - inte på fråge-id:ts form, eftersom id:na
  # varierar mellan åren (q1_02 2025, vbc/status 2022). Allt annat tolkas som format B (SPSS).
  format <- if (any(celler$kolumn >= 3 & celler$cell == "Count") && any(celler$kolumn >= 3 & celler$cell == "%")) {
    "C"
  } else if (any(celler$kolumn == 2 & stringr::str_detect(celler$cell, "^Antal intervjuer"))) {
    "A"
  } else {
    "B"
  }
  if (!tyst) message(ar, " / ", flik, ": format ", format)

  resultat <- switch(
    format,
    A = betalningsvanor_tolka_format_a(celler),
    B = betalningsvanor_tolka_format_b(celler, flik),
    C = betalningsvanor_tolka_format_c(celler)
  )

  if (is.null(resultat) || nrow(resultat) == 0) {
    warning(ar, " / ", flik, ": inga rader tolkades", call. = FALSE)
    return(NULL)
  }
  dplyr::mutate(resultat, ar = ar, underlag = underlag, flik = flik, format = format, .before = 1)
}

# Format A: "Tabeller" (2022 och 2025)

#' @noRd
betalningsvanor_tolka_format_a <- function(celler) {
  fraga_id <- celler |>
    dplyr::filter(.data$kolumn == 1) |>
    dplyr::select("rad", fraga_id = "cell")

  celler |>
    dplyr::filter(.data$kolumn > 1) |>
    dplyr::inner_join(fraga_id, by = "rad") |>
    dplyr::group_split(.data$fraga_id) |>
    purrr::map(betalningsvanor_tolka_en_tabell_a) |>
    purrr::list_rbind()
}

#' @noRd
betalningsvanor_tolka_en_tabell_a <- function(t) {
  etiketter <- dplyr::filter(t, .data$kolumn == 2)

  rad_intervjuer <- etiketter$rad[stringr::str_detect(etiketter$cell, "^Antal intervjuer")]
  if (length(rad_intervjuer) == 0) {
    warning("Fråga ", t$fraga_id[1], ": hittade ingen rad 'Antal intervjuer' - hoppar över")
    return(NULL)
  }
  rad_intervjuer <- min(rad_intervjuer)

  rad_viktad <- etiketter$rad[stringr::str_detect(etiketter$cell, "^Viktad bas")]
  rad_sista_bas <- max(c(rad_intervjuer, rad_viktad))

  fraga <- etiketter |>
    dplyr::filter(.data$rad < rad_intervjuer) |>
    dplyr::slice_min(.data$rad, n = 1) |>
    dplyr::pull("cell")
  if (length(fraga) == 0) fraga <- NA_character_

  varden <- dplyr::filter(t, .data$kolumn >= 3)
  grupp_rad <- rad_intervjuer - 1

  viktad <- if (length(rad_viktad) > 0) {
    betalningsvanor_hamta_rad(varden, min(rad_viktad), "viktad_bas")
  } else {
    tibble::tibble(kolumn = integer(), viktad_bas = character())
  }

  grupper <- tibble::tibble(kolumn = sort(unique(varden$kolumn))) |>
    dplyr::left_join(betalningsvanor_hamta_rad(varden, grupp_rad, "grupp"), by = "kolumn") |>
    dplyr::left_join(betalningsvanor_hamta_rad(varden, grupp_rad - 1, "gruppvariabel"), by = "kolumn") |>
    dplyr::left_join(betalningsvanor_hamta_rad(varden, rad_intervjuer, "bas"), by = "kolumn") |>
    dplyr::left_join(viktad, by = "kolumn") |>
    dplyr::arrange(.data$kolumn) |>
    tidyr::fill("gruppvariabel") |>
    dplyr::filter(!is.na(.data$grupp)) |>
    dplyr::mutate(
      gruppvariabel = dplyr::coalesce(.data$gruppvariabel, .data$grupp),
      bas = betalningsvanor_till_tal(.data$bas),
      viktad_bas = betalningsvanor_till_tal(.data$viktad_bas)
    )

  svar <- t |>
    dplyr::filter(.data$kolumn == 2, .data$rad > rad_sista_bas) |>
    dplyr::select("rad", svar = "cell")

  t |>
    dplyr::filter(.data$kolumn >= 3, .data$rad > rad_sista_bas) |>
    dplyr::inner_join(svar, by = "rad") |>
    dplyr::inner_join(grupper, by = "kolumn") |>
    dplyr::transmute(
      fraga_id = t$fraga_id[1],
      fraga = fraga,
      .data$svar, .data$gruppvariabel, .data$grupp,
      andel = betalningsvanor_till_tal(.data$cell),
      antal = NA_real_,
      .data$bas, .data$viktad_bas
    )
}

# Format C: korstabell med Count/% (2023). Tre rubrikrader högst upp (redovisningsvariabel, redovisningsgrupp,
# Count/%), sedan ett block per fråga: frågetexten i kolumn 1 på blockets första rad, svarsalternativ i
# kolumn 2 och raderna "Weighted base" och "Unweighted base" sist. Count är viktat antal och % en andel
# mellan 0 och 1 (blir procent 0-100 här, som i övriga format). Signifikansfärgerna i filen läses inte.

#' @noRd
betalningsvanor_tolka_format_c <- function(celler) {
  rubrikrad <- celler |>
    dplyr::filter(.data$kolumn >= 3, .data$cell == "Count") |>
    dplyr::pull("rad") |>
    min()

  varden <- dplyr::filter(celler, .data$kolumn >= 3)
  count_kolumner <- varden$kolumn[varden$rad == rubrikrad & varden$cell == "Count"]

  grupper <- tibble::tibble(kolumn = sort(count_kolumner)) |>
    dplyr::left_join(betalningsvanor_hamta_rad(varden, rubrikrad - 1, "grupp"), by = "kolumn") |>
    dplyr::left_join(betalningsvanor_hamta_rad(varden, rubrikrad - 2, "gruppvariabel"), by = "kolumn") |>
    dplyr::arrange(.data$kolumn) |>
    tidyr::fill("gruppvariabel") |>
    dplyr::mutate(gruppvariabel = dplyr::coalesce(.data$gruppvariabel, .data$grupp))

  data <- dplyr::filter(celler, .data$rad > rubrikrad)

  etiketter <- data |>
    dplyr::filter(.data$kolumn %in% 1:2) |>
    dplyr::mutate(kolumn = dplyr::if_else(.data$kolumn == 1, "fraga", "svar")) |>
    tidyr::pivot_wider(id_cols = "rad", names_from = "kolumn", values_from = "cell")
  if (!"fraga" %in% names(etiketter)) etiketter$fraga <- NA_character_
  if (!"svar" %in% names(etiketter)) etiketter$svar <- NA_character_
  etiketter <- etiketter |>
    dplyr::arrange(.data$rad) |>
    dplyr::mutate(block = cumsum(!is.na(.data$fraga))) |>
    dplyr::filter(.data$block > 0, !is.na(.data$svar)) |>
    tidyr::fill("fraga")

  tal <- dplyr::filter(data, .data$kolumn >= 3) |>
    dplyr::mutate(tal = betalningsvanor_till_tal(.data$cell))
  antal <- tal |>
    dplyr::filter(.data$kolumn %in% count_kolumner) |>
    dplyr::select("rad", "kolumn", antal = "tal")
  andel <- tal |>
    dplyr::filter((.data$kolumn - 1L) %in% count_kolumner) |>
    dplyr::mutate(kolumn = .data$kolumn - 1L) |>
    dplyr::select("rad", "kolumn", andel = "tal")

  langt <- etiketter |>
    dplyr::inner_join(antal, by = "rad") |>
    dplyr::left_join(andel, by = c("rad", "kolumn")) |>
    dplyr::inner_join(grupper, by = "kolumn")

  baser <- langt |>
    dplyr::filter(.data$svar %in% c("Weighted base", "Unweighted base")) |>
    dplyr::select("block", "kolumn", "svar", "antal") |>
    tidyr::pivot_wider(names_from = "svar", values_from = "antal")
  if (!"Weighted base" %in% names(baser)) baser[["Weighted base"]] <- NA_real_
  if (!"Unweighted base" %in% names(baser)) baser[["Unweighted base"]] <- NA_real_
  baser <- dplyr::rename(baser, viktad_bas = "Weighted base", bas = "Unweighted base")

  langt |>
    dplyr::filter(!.data$svar %in% c("Weighted base", "Unweighted base")) |>
    dplyr::left_join(baser, by = c("block", "kolumn")) |>
    dplyr::transmute(
      fraga_id = NA_character_, .data$fraga, .data$svar, .data$gruppvariabel, .data$grupp,
      andel = .data$andel * 100, .data$antal, .data$bas, .data$viktad_bas
    )
}

# Format B: SPSS (2018, 2020)

#' @noRd
betalningsvanor_tolka_format_b <- function(celler, flik) {
  # Rubrikrader = rader utan text i kolumn 1-2 men med innehåll längre till höger
  rader <- celler |>
    dplyr::summarise(
      har_text = any(.data$kolumn %in% 1:2),
      har_varden = any(.data$kolumn >= 3),
      .by = "rad"
    ) |>
    dplyr::arrange(.data$rad) |>
    dplyr::mutate(
      rubrik = !.data$har_text & .data$har_varden,
      block = cumsum(.data$rubrik & !dplyr::lag(.data$rubrik, default = FALSE))
    ) |>
    dplyr::filter(.data$block > 0)

  celler |>
    dplyr::inner_join(dplyr::select(rader, "rad", "rubrik", "block"), by = "rad") |>
    dplyr::group_split(.data$block) |>
    purrr::map(\(b) {
      betalningsvanor_tolka_ett_block_b(
        block = dplyr::select(b, "rad", "kolumn", "cell"),
        rubrikrader = unique(b$rad[b$rubrik]),
        flik = flik
      )
    }) |>
    purrr::list_rbind()
}

#' @noRd
betalningsvanor_tolka_ett_block_b <- function(block, rubrikrader, flik) {
  rubrikrader <- sort(rubrikrader)
  n_rubrik <- length(rubrikrader)
  matt_rad <- rubrikrader[n_rubrik]
  grupp_rad <- if (n_rubrik >= 2) rubrikrader[n_rubrik - 1] else NA_integer_
  gv_rad <- if (n_rubrik >= 3) rubrikrader[n_rubrik - 2] else NA_integer_

  varden <- dplyr::filter(block, .data$kolumn >= 3)

  kolumninfo <- tibble::tibble(kolumn = sort(unique(varden$kolumn))) |>
    dplyr::left_join(betalningsvanor_hamta_rad(varden, matt_rad, "matt"), by = "kolumn") |>
    dplyr::left_join(betalningsvanor_hamta_rad(varden, grupp_rad, "grupp"), by = "kolumn") |>
    dplyr::left_join(betalningsvanor_hamta_rad(varden, gv_rad, "gruppvariabel"), by = "kolumn") |>
    dplyr::arrange(.data$kolumn) |>
    tidyr::fill("grupp", "gruppvariabel") |>
    dplyr::mutate(
      gruppvariabel = dplyr::coalesce(.data$gruppvariabel, flik),
      grupp = dplyr::coalesce(.data$grupp, "Total"),
      matt = dplyr::case_when(
        stringr::str_detect(tolower(.data$matt), "procent") ~ "andel",
        stringr::str_detect(tolower(.data$matt), "antal") ~ "antal",
        .default = NA_character_
      )
    ) |>
    dplyr::filter(!is.na(.data$matt))

  datarader <- dplyr::filter(block, .data$rad > matt_rad)

  radtext <- datarader |>
    dplyr::filter(.data$kolumn %in% 1:2) |>
    dplyr::mutate(kolumn = dplyr::if_else(.data$kolumn == 1, "fraga", "svar")) |>
    tidyr::pivot_wider(id_cols = "rad", names_from = "kolumn", values_from = "cell")
  if (!"fraga" %in% names(radtext)) radtext$fraga <- NA_character_
  if (!"svar" %in% names(radtext)) radtext$svar <- NA_character_

  radtext <- radtext |>
    dplyr::arrange(.data$rad) |>
    tidyr::fill("fraga") |>
    dplyr::filter(!is.na(.data$svar))

  langt <- datarader |>
    dplyr::filter(.data$kolumn >= 3) |>
    dplyr::inner_join(radtext, by = "rad") |>
    dplyr::inner_join(kolumninfo, by = "kolumn") |>
    dplyr::mutate(varde = betalningsvanor_till_tal(.data$cell)) |>
    tidyr::pivot_wider(
      id_cols = c("rad", "fraga", "svar", "gruppvariabel", "grupp"),
      names_from = "matt", values_from = "varde"
    )
  if (!"andel" %in% names(langt)) langt$andel <- NA_real_
  if (!"antal" %in% names(langt)) langt$antal <- NA_real_

  # "Total"-raden (2020: "Totalt") i varje fråga är basen (antal svarande på frågan). I filer med bara
  # procentkolumn (2020) står antalet i procentkolumnen.
  ar_total <- langt$svar %in% c("Total", "Totalt")
  baser <- langt[ar_total, ] |>
    dplyr::transmute(.data$fraga, .data$gruppvariabel, .data$grupp, bas = dplyr::coalesce(.data$antal, .data$andel))

  langt |>
    dplyr::filter(!ar_total) |>
    dplyr::left_join(baser, by = c("fraga", "gruppvariabel", "grupp")) |>
    dplyr::transmute(
      fraga_id = NA_character_, .data$fraga, .data$svar, .data$gruppvariabel, .data$grupp,
      .data$andel, .data$antal, .data$bas, viktad_bas = NA_real_
    )
}
