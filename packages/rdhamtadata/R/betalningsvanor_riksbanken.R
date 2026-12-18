# Riksbankens "Svenska folkets betalningsvanor" (sifferunderlag), alla tillgängliga år i ett gemensamt
# tidy-dataset. Filerna finns i tre format; funktionen tolkar två av dem:
#   A) "Tabeller"-format (2022 och 2025): ett block per fråga, raden "Antal intervjuer" i kolumn 2
#   B) SPSS-format (2018, 2020): en flik per redovisningsvariabel, kolumnpar Antal/Procent
#   C) 2023 års fil är en korstabell med Count/% i en enda flik och tolkas inte (ger en varning)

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
#' (SPSS-format, kolumnen `format` = `"B"`) samt 2022 och 2025 (`"A"`). Filen för 2023 är en korstabell
#' i ett annat format som inte tolkas; den ger en varning och finns inte i resultatet. Frågornas ordalydelse
#' och urvalet av redovisningsgrupper skiljer mellan åren, så jämför år på `fraga` och `svar` med
#' försiktighet. Nya års filer fungerar bara om de följer något av formaten; annars kommer varningen
#' "inga rader tolkades".
#'
#' @param ar Vilka undersökningsår som ska hämtas, t.ex. `c(2022, 2025)`. `NULL` = alla som finns.
#' @param mapp Mapp där Excelfilerna sparas. Standard är en temporär mapp.
#' @param ladda_ner_igen `TRUE` (standard) laddar ner filerna på nytt; `FALSE` använder filer som redan
#'   finns i `mapp`.
#' @param returnera_ra `TRUE` returnerar rådata, en rad per Excel-cell (`ar`, `flik_nr`, `flik`, `rad`,
#'   `kolumn`, `cell`), t.ex. för att undersöka ett nytt filformat.
#' @param hoppa_over_flikar Reguljärt uttryck för flikar som inte innehåller data och hoppas över.
#' @param sida_url Sidan där filerna länkas.
#' @param tyst `TRUE` döljer meddelanden om nedladdning och format.
#'
#' @return En tibble med kolumnerna `ar`, `flik`, `format` (`"A"` eller `"B"`), `fraga_id` (bara format
#'   A), `fraga`, `svar`, `gruppvariabel`, `grupp`, `andel` (procent, 0-100), `antal` (antal svarande, bara
#'   format B), `bas` (antal intervjuer i format A, antal svarande på frågan i format B) och `viktad_bas`
#'   (bara format A). Med `returnera_ra = TRUE` i stället rådatat.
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
    tyst = FALSE
) {
  filer <- betalningsvanor_hitta_filer(sida_url, tyst = tyst)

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
    if (!tyst) message("Nedladdad: ", basename(sokvag))
  })

  ra <- betalningsvanor_las_ra(filer)
  if (returnera_ra) return(ra)

  betalningsvanor_tolka(ra, hoppa_over_flikar = hoppa_over_flikar, tyst = tyst)
}

# ---- Hitta och läsa filer ----

#' @noRd
betalningsvanor_reserv_urler <- c(
  "/globalassets/media/statistik/betalningsstatistik/2025/sifferunderlag-svenska-folkets-betalningsvanor-2025.xlsx",
  "/globalassets/media/statistik/betalningsstatistik/2023/sifferunderlag-svenska-folkets-betalningsvanor-2023.xlsx",
  "/globalassets/media/statistik/betalningsstatistik/2022/sifferunderlag-svenska-folkets-betalningsvanor-2022.xlsx",
  "/globalassets/media/statistik/betalningsstatistik/2020/sifferunderlag-svenska-folkets-betalningsvanor-2020.xls",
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
      stringr::str_subset("svenska-folkets-betalningsvanor-\\d{4}\\.xlsx?$") |>
      unique()

    if (length(lankar) == 0) {
      warning("Hittade inga fillänkar på sidan - använder reservlistan", call. = FALSE)
      betalningsvanor_reserv_urler
    } else lankar
  }

  urler <- purrr::map_chr(urler, \(u) if (stringr::str_starts(u, "http")) u else paste0(bas_url, u))

  tibble::tibble(
    url = urler,
    ar = as.integer(stringr::str_extract(urler, "(?<=-)\\d{4}(?=\\.xlsx?$)"))
  ) |>
    dplyr::arrange(.data$ar)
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
    dplyr::mutate(flik_nr = dplyr::row_number(), .by = "ar") |>
    dplyr::mutate(celler = purrr::map2(.data$sokvag, .data$flik, betalningsvanor_las_flik_ra)) |>
    tidyr::unnest("celler") |>
    dplyr::select("ar", "flik_nr", "flik", "rad", "kolumn", "cell")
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
    purrr::pmap(\(ar, flik_nr, flik, celler) betalningsvanor_tolka_flik(celler, ar, flik, tyst)) |>
    purrr::list_rbind() |>
    dplyr::mutate(dplyr::across(c("fraga", "svar", "gruppvariabel", "grupp"), betalningsvanor_stada_text))
}

#' @noRd
betalningsvanor_tolka_flik <- function(celler, ar, flik, tyst = FALSE) {
  # Format A känns igen på raden "Antal intervjuer" i kolumn 2 - inte på fråge-id:ts
  # form, eftersom id:na varierar mellan åren (q1_02 2025, vbc/status 2022)
  ar_format_a <- any(celler$kolumn == 2 & stringr::str_detect(celler$cell, "^Antal intervjuer"))
  format <- if (ar_format_a) "A" else "B"
  if (!tyst) message(ar, " / ", flik, ": format ", format)

  resultat <- if (ar_format_a) betalningsvanor_tolka_format_a(celler) else betalningsvanor_tolka_format_b(celler, flik)

  if (is.null(resultat) || nrow(resultat) == 0) {
    warning(ar, " / ", flik, ": inga rader tolkades")
    return(NULL)
  }
  dplyr::mutate(resultat, ar = ar, flik = flik, format = format, .before = 1)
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

  # "Total"-raden i varje fråga är basen (antal svarande på frågan)
  baser <- langt |>
    dplyr::filter(.data$svar == "Total") |>
    dplyr::select("fraga", "gruppvariabel", "grupp", bas = "antal")

  langt |>
    dplyr::filter(.data$svar != "Total") |>
    dplyr::left_join(baser, by = c("fraga", "gruppvariabel", "grupp")) |>
    dplyr::transmute(
      fraga_id = NA_character_, .data$fraga, .data$svar, .data$gruppvariabel, .data$grupp,
      .data$andel, .data$antal, .data$bas, viktad_bas = NA_real_
    )
}
