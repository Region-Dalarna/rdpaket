#' Diagram: arbetslöshet över tid efter födelseland och kön (Arbetsförmedlingen)
#'
#' Ett stapeldiagram över andelen inskrivna arbetslösa (procent av
#' arbetskraften) per år från 2008 för vald region, uppdelat på kön och med
#' en facett vardera för inrikes och utrikes födda. Årsvärdena är medelvärden
#' av månadsdata. Data laddas automatiskt ned som Excelfiler från
#' Arbetsförmedlingens sida för tidigare statistik och tidsserier, där en
#' äldre serie (till och med 2022) och en nyare (från 2023) slås ihop.
#'
#' Arbetsförmedlingens data saknar regionkoder, så regionen väljs med namn.
#' Namnet tolkas förlåtande: versaler spelar ingen roll, "Dalarna",
#' "Dalarnas län" och "Region Dalarna" ger alla Dalarnas län, och en
#' regionkod (t.ex. "20" eller "2080") översätts till namn. Om ett namn
#' finns både som län och kommun (t.ex. "Uppsala") väljs länet; skriv
#' "Uppsala kommun" för kommunen. Hittas ingen region stoppar funktionen med
#' förslag på liknande namn.
#'
#' @param utmapp Mapp där figuren sparas. Måste finnas om
#'   `skriv_diagramfil = TRUE`.
#' @param region Vilken region (län, kommun eller riket) som ska visas, med
#'   namn (t.ex. "Dalarna", "Dalarnas län", "Falun") eller regionkod. En
#'   region åt gången.
#' @param skriv_diagramfil Skall figuren sparas.
#' @param returnera_data Skall data läggas i R-studios globala miljö.
#' @param returnera_figur Skall en lista med figuren returneras.
#' @param diag_fargvekt Vilka färger som ska användas i diagrammet (en per
#'   kön).
#' @param data_namm Namn på dataobjektet som läggs i globala miljön om
#'   `returnera_data = TRUE`.
#'
#' @return En namngiven lista med ett `ggplot`-objekt.
#' @export
diag_arbetsloshet_tidsserie_af <- function(utmapp = rdverktyg::utskriftsmapp(),
                                           region = "Dalarnas län",
                                           skriv_diagramfil = TRUE,
                                           returnera_data = FALSE,
                                           returnera_figur = TRUE,
                                           diag_fargvekt = rddiagram::diagramfarger("kon"),
                                           data_namm = "arbetslosa_af_tidsserie_df") {

  utmapp <- rddiagramkatalog:::intern_sakerstall_utmapp(utmapp, skriv_diagramfil)

  gg_list <- list()

  if (length(region) != 1 || is.na(region) || trimws(region) == "") {
    stop("`region` ska vara ett namn eller en regionkod, en region åt gången.", call. = FALSE)
  }

  # ========================================== Hittar länkarna ============================================
  af_url <- "https://arbetsformedlingen.se/statistik/sok-statistik/tidigare-statistik-tidsserier"

  af_sida <- tryCatch(
    rvest::read_html(af_url),
    error = function(e) {
      stop("Kunde inte läsa in Arbetsförmedlingens statistiksida (", af_url, ").\n",
           "Kontrollera internetanslutningen och att sidan finns kvar.\n",
           "Ursprungligt fel: ", conditionMessage(e), call. = FALSE)
    })

  af_url_lankar <- af_sida |>
    rvest::html_elements("a") |>
    rvest::html_attr("href") |>
    purrr::discard(is.na)

  avkodade_lankar <- purrr::map_chr(af_url_lankar, utils::URLdecode)

  # Hittar en länk utifrån ett mönster (exklusive årsgenomsnitt) och gör den absolut
  hitta_lank <- function(monster) {
    index <- which(stringr::str_detect(avkodade_lankar, monster) &
                     !stringr::str_detect(avkodade_lankar, "(?i)arsgenomsnitt"))
    if (length(index) == 0) {
      stop("Hittade ingen länk med \"", monster, "\" på ", af_url, ".\n",
           "Arbetsförmedlingen kan ha bytt namn på filen eller flyttat den.", call. = FALSE)
    }
    lank <- af_url_lankar[index[1]]
    if (!startsWith(lank, "http")) lank <- paste0("https://arbetsformedlingen.se", lank)
    lank
  }

  # Äldre serien (till och med 2022-12, "reg") och nyare serien (från 2023-01, "bas")
  url_old <- hitta_lank("web-inskrivna-arbetslosa-andel-av-reg")
  url_new <- hitta_lank("web-inskrivna-arbetslosa-andel-av-bas")

  # ========================================== Läser in data ============================================
  old_df <- intern_af_hamta_andel_url(url_old)
  new_df <- intern_af_hamta_andel_url(url_new)

  cutoff_datum <- "2022-12"
  cutoff_ar <- stringr::str_sub(cutoff_datum, 1, 4)

  alla_regioner_df <- intern_af_kombinera_serier(old_df, new_df, cutoff = cutoff_datum)

  varde_kol <- c("Inrikes KVI", "Inrikes MÄN", "Utrikes KVI", "Utrikes MÄN")
  saknade_kol <- setdiff(c("KOM", "PERIOD", varde_kol), names(alla_regioner_df))
  if (length(saknade_kol) > 0) {
    stop("Följande kolumner saknas i Arbetsförmedlingens data: ", paste(saknade_kol, collapse = ", "), ".\n",
         "Filernas layout kan ha ändrats.", call. = FALSE)
  }

  # ========================================== Väljer region ============================================
  # Gör om ett regionnamn till en jämförbar nyckel: gemener, utan "region ", " kommun", " län" och
  # genitiv-s, samt "sverige" -> "riket"
  region_nyckel <- function(x) {
    x <- x |>
      tolower() |>
      trimws() |>
      stringr::str_remove("^region ") |>
      stringr::str_remove(" (kommun|län)$") |>
      stringr::str_remove("s$")
    dplyr::if_else(x %in% c("sverige", "riket", "rike"), "riket", x)
  }

  tillgangliga <- sort(unique(alla_regioner_df$KOM))
  ar_lan <- stringr::str_detect(tillgangliga, " län$")

  inmatning <- trimws(region)

  # En regionkod översätts till namn
  if (stringr::str_detect(inmatning, "^\\d+$")) {
    inmatning <- rdverktyg::hamtaregion_kod_namn(inmatning)$region
  }

  vald_region <- tillgangliga[tolower(tillgangliga) == tolower(inmatning)]

  if (length(vald_region) != 1) {
    # Typ av region om användaren angett det ("kommun" respektive "län"/"region")
    tillatna <- rep(TRUE, length(tillgangliga))
    if (stringr::str_detect(tolower(inmatning), "kommun$")) tillatna <- !ar_lan
    if (stringr::str_detect(tolower(inmatning), "(län$|^region )")) tillatna <- ar_lan

    kandidater <- tillgangliga[region_nyckel(tillgangliga) == region_nyckel(inmatning) & tillatna]

    if (length(kandidater) > 1) {
      # Finns både som län och kommun (t.ex. Uppsala): länet väljs
      vald_region <- kandidater[stringr::str_detect(kandidater, " län$")][1]
      message("\"", region, "\" finns både som län och kommun - ", vald_region, " används. ",
              "Skriv t.ex. \"", region, " kommun\" för kommunen.")
    } else if (length(kandidater) == 1) {
      vald_region <- kandidater
      message("Region \"", region, "\" tolkades som ", vald_region, ".")
    } else {
      forslag <- agrep(region, tillgangliga, max.distance = 0.2, ignore.case = TRUE, value = TRUE)
      stop("Hittade ingen region som matchar \"", region, "\" i Arbetsförmedlingens data.",
           if (length(forslag) > 0) paste0("\nMenade du: ", paste(utils::head(forslag, 5), collapse = ", "), "?") else "",
           call. = FALSE)
    }
  }

  regioner_df <- alla_regioner_df |>
    dplyr::filter(KOM == vald_region) |>
    tidyr::separate(PERIOD, c("Ar", "Manad"), "-") |>
    dplyr::rename(Region = KOM) |>
    dplyr::mutate(Ar = as.integer(Ar),
                  Manad = as.integer(Manad),
                  # Värden som inte kan tolkas som tal (t.ex. sekretessmarkeringar) blir NA
                  dplyr::across(dplyr::all_of(varde_kol),
                                \(x) suppressWarnings(as.numeric(stringr::str_remove_all(as.character(x), "\\s")))))

  # ========================================== Diagramtext ============================================
  # Senaste månaden i det (ofta ofullständiga) senaste året
  svenska_manadsnamn <- c("januari", "februari", "mars", "april", "maj", "juni",
                          "juli", "augusti", "september", "oktober", "november", "december")

  senaste_ar <- max(regioner_df$Ar)
  senaste_manad_nr <- max(regioner_df$Manad[regioner_df$Ar == senaste_ar])
  senaste_manad_namn <- svenska_manadsnamn[senaste_manad_nr]

  # Åldersintervallen (t.ex. "16-64 år"/"16-65 år") ur filernas rubrikrader
  alder_forekomster <- c(attr(old_df, "rubrik"), attr(new_df, "rubrik")) |>
    stringr::str_extract("\\d{2}-\\d{2} år") |>
    unique() |>
    sort()
  alder_forekomster <- alder_forekomster[!is.na(alder_forekomster)]

  alder_capt <- if (length(alder_forekomster) >= 2) {
    paste0("Inskrivna arbetslösa i procent av arbetskraften. Till och med ", cutoff_ar, ", ",
           alder_forekomster[1], ", därefter ", alder_forekomster[2], ".")
  } else if (length(alder_forekomster) == 1) {
    paste0("Inskrivna arbetslösa i procent av arbetskraften (", alder_forekomster[1], ").")
  } else {
    "Inskrivna arbetslösa i procent av arbetskraften."
  }

  # ========================================== Bearbetning ============================================
  manad_df <- regioner_df |>
    dplyr::select(Ar, Manad, Region, dplyr::all_of(varde_kol)) |>
    tidyr::pivot_longer(dplyr::all_of(varde_kol), names_to = "Grupp", values_to = "Arbetslöshet") |>
    tidyr::separate(Grupp, c("Grupp", "Kon"), sep = " ", extra = "merge") |>
    dplyr::mutate(Kon = dplyr::if_else(Kon == "KVI", "Kvinnor", "Män"),
                  Grupp = dplyr::if_else(Grupp == "Inrikes", "Inrikes födda", "Utrikes födda"))

  # Kontroll av saknade månadsvärden (NA). Årsmedelvärdet beräknas på tillgängliga månader.
  saknas_df <- manad_df |>
    dplyr::filter(is.na(Arbetslöshet))

  saknas_capt <- NULL
  if (nrow(saknas_df) > 0) {
    saknas_ar <- sort(unique(saknas_df$Ar))

    warning(nrow(saknas_df), " månadsvärden saknas för ", vald_region, " (år ",
            paste(saknas_ar, collapse = ", "), "; ",
            paste(unique(paste(saknas_df$Grupp, tolower(saknas_df$Kon))), collapse = ", "),
            "). Årsmedelvärdet för berörda år bygger på tillgängliga månader.", call. = FALSE)

    saknas_capt <- stringr::str_wrap(
      paste0("Uppgift saknas för vissa månader år ", rdverktyg::list_komma_och(saknas_ar),
             "; årsmedelvärdet för dessa år bygger på tillgängliga månader."),
      width = 110)
  }

  andel_df <- manad_df |>
    dplyr::group_by(Ar, Region, Grupp, Kon) |>
    dplyr::summarise(Arbetslöshet = if (all(is.na(Arbetslöshet))) NA_real_ else mean(Arbetslöshet, na.rm = TRUE) * 100,
                     .groups = "drop")

  if (returnera_data == TRUE) {
    assign(data_namm, andel_df, envir = .GlobalEnv)
  }

  # ========================================== Diagram ============================================
  diagram_capt <- paste(c(
    "Källa: Arbetsförmedlingen.",
    "Bearbetning: Samhällsanalys, Region Dalarna.",
    "Diagramförklaring: Månadsdata. Diagrammet visar årsmedelvärden.",
    alder_capt,
    paste0("Data för ", senaste_ar, " till och med ", senaste_manad_namn, "."),
    saknas_capt), collapse = "\n")

  diagramtitel <- paste0("Arbetslöshet i ", vald_region)
  diagramfilnamn <- paste0("arbetsloshet_tidsserie_bakgrund_", vald_region, ".png")

  gg_obj <- rddiagram::SkapaStapelDiagram(
    skickad_df = andel_df |>
      dplyr::filter(!is.na(Arbetslöshet)) |>
      dplyr::mutate(Ar = as.character(Ar)),
    skickad_x_var = "Ar",
    skickad_y_var = "Arbetslöshet",
    skickad_x_grupp = "Kon",
    manual_x_axis_text_vjust = 1,
    manual_x_axis_text_hjust = 1,
    manual_color = diag_fargvekt,
    diagram_titel = diagramtitel,
    diagram_capt = diagram_capt,
    facet_legend_bottom = TRUE,
    stodlinjer_avrunda_fem = TRUE,
    facet_grp = "Grupp",
    facet_scale = "fixed",
    x_axis_lutning = 45,
    manual_y_axis_title = "procent",
    output_mapp = utmapp,
    filnamn_diagram = diagramfilnamn,
    skriv_till_diagramfil = skriv_diagramfil)

  gg_list <- c(gg_list, list(gg_obj))
  names(gg_list)[[length(gg_list)]] <- diagramfilnamn |> stringr::str_remove(".png")

  if (returnera_figur == TRUE) return(gg_list)
}


# ==================================================================================================
# Interna hjälpfunktioner för Arbetsförmedlingens Excelfiler med inskrivna arbetslösa som andel av
# arbetskraften. Filerna innehåller data i en pivottabell, som läses direkt ur pivot-cachen (XML)
# i xlsx-filen. Exporteras inte.
# ==================================================================================================

#' Läser pivot-cachen i en xlsx-fil till en data.frame (alla kolumner som text)
#' @noRd
intern_af_las_pivot_cache <- function(sokvag, cache_num = 1) {
  tmp <- tempfile()
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  utils::unzip(sokvag, exdir = tmp)
  
  def_sokvag <- file.path(tmp, "xl/pivotCache", paste0("pivotCacheDefinition", cache_num, ".xml"))
  rec_sokvag <- file.path(tmp, "xl/pivotCache", paste0("pivotCacheRecords", cache_num, ".xml"))
  
  if (!file.exists(def_sokvag) || !file.exists(rec_sokvag)) {
    stop("Hittade ingen pivot-cache (nr ", cache_num, ") i Arbetsförmedlingens fil. ",
         "Filens format kan ha ändrats.", call. = FALSE)
  }
  
  def <- xml2::read_xml(def_sokvag)
  rec <- xml2::read_xml(rec_sokvag)
  ns <- xml2::xml_ns(def)
  
  # Bara databasfält (inte beräknade fält i pivottabellen)
  alla_falt <- xml2::xml_find_all(def, ".//d1:cacheField", ns)
  db_falt_attr <- xml2::xml_attr(alla_falt, "databaseField")
  db_falt <- alla_falt[is.na(db_falt_attr) | db_falt_attr == "1"]
  faltnamn <- xml2::xml_attr(db_falt, "name")
  
  # Delade värden per fält (poster refererar till dem med index)
  delade_varden <- purrr::map(db_falt, function(f) {
    xml2::xml_attr(xml2::xml_find_all(f, ".//d1:sharedItems/*", ns), "v")
  })
  
  poster <- xml2::xml_find_all(rec, ".//d1:r", ns)
  
  rader <- purrr::map(poster, function(r) {
    celler <- xml2::xml_children(r)
    purrr::map_chr(seq_along(celler), function(i) {
      cell <- celler[[i]]
      tagg <- xml2::xml_name(cell)
      if (tagg == "x") {
        delade_varden[[i]][as.integer(xml2::xml_attr(cell, "v")) + 1]
      } else if (tagg == "m") {
        NA_character_
      } else {
        xml2::xml_attr(cell, "v")
      }
    })
  })
  
  df <- as.data.frame(do.call(rbind, rader), stringsAsFactors = FALSE)
  names(df) <- make.unique(faltnamn)
  df
}

#' Beräknar andelar (inskrivna arbetslösa / arbetskraft) för kommuner, län och riket
#' @noRd
intern_af_berakna_andelar <- function(sokvag, cache_num = 1) {
  
  # Andel = täljare / nämnare, enligt Arbetsförmedlingens beräknade fält i pivottabellen
  berakningar <- tibble::tribble(
    ~namn,           ~taljare,  ~namnare,
    "Totalt",        "TOTSOK",  "TOTAK",
    "Kvinnor",       "KVISOK",  "KVIAK",
    "Män",           "MANSOK",  "MANAK",
    "Unga 18-24",    "UNGSOK",  "UNGAK",
    "Unga KVI",      "UNGKSOK", "UNGKAK",
    "Unga MÄN",      "UNGMSOK", "UNGMAK",
    "Äldre 55-64",   "GAMSOK",  "GAMAK",
    "Äldre KVI",     "GAMKSOK", "GAMKAK",
    "Äldre MÄN",     "GAMMSOK", "GAMMAK",
    "Inrikesfödda",  "INRSOK",  "INRAK",
    "Inrikes KVI",   "INRKSOK", "INRKAK",
    "Inrikes MÄN",   "INRMSOK", "INRMAK",
    "Utrikesfödda",  "UTRSOK",  "UTRAK",
    "Utrikes KVI",   "UTRKSOK", "UTRKAK",
    "Utrikes MÄN",   "UTRMSOK", "UTRMAK",
    "Förgymn",       "FGSOK",   "FGAK",
    "Fg KVI",        "FGKSOK",  "FGKAK",
    "Fg MÄN",        "FGMSOK",  "FGMAK",
    "Gymn",          "GYSOK",   "GYAK",
    "Gy KVI",        "GYKSOK",  "GYKAK",
    "Gy MÄN",        "GYMSOK",  "GYMAK",
    "Eftergymn",     "EGSOK",   "EGAK",
    "Eg KVI",        "EGKSOK",  "EGKAK",
    "Eg MÄN",        "EGMSOK",  "EGMAK")
  
  antal_df <- intern_af_las_pivot_cache(sokvag, cache_num = cache_num)
  
  saknade_kol <- setdiff(c("PERIOD", "LAN", "KOM"), names(antal_df))
  if (length(saknade_kol) > 0) {
    stop("Följande fält saknas i Arbetsförmedlingens pivot-cache: ", paste(saknade_kol, collapse = ", "), ".",
         call. = FALSE)
  }

  # Andelar beräknas bara där både täljare och nämnare finns i filen
  berakningar <- berakningar |>
    dplyr::filter(taljare %in% names(antal_df), namnare %in% names(antal_df))
  
  num_kol <- setdiff(names(antal_df), c("PERIOD", "LAN", "KOM"))
  
  # Bara riktiga kommunrader, så att tomma/trasiga rader inte räknas in i läns- och rikstotalerna
  kommun_df <- antal_df |>
    dplyr::mutate(dplyr::across(dplyr::all_of(num_kol), \(x) suppressWarnings(as.numeric(x)))) |>
    dplyr::filter(!is.na(LAN), !is.na(KOM))
  
  # Läns- och rikstotaler: antalen summeras över kommunerna INNAN andelarna beräknas
  lan_totaler <- kommun_df |>
    dplyr::group_by(PERIOD, LAN) |>
    dplyr::summarise(dplyr::across(dplyr::all_of(num_kol), \(x) sum(x, na.rm = TRUE)), .groups = "drop") |>
    dplyr::mutate(KOM = LAN)
  
  riket_totaler <- kommun_df |>
    dplyr::group_by(PERIOD) |>
    dplyr::summarise(dplyr::across(dplyr::all_of(num_kol), \(x) sum(x, na.rm = TRUE)), .groups = "drop") |>
    dplyr::mutate(LAN = "Sverige", KOM = "Sverige")
  
  andel_df <- dplyr::bind_rows(kommun_df, lan_totaler, riket_totaler)
  
  for (i in seq_len(nrow(berakningar))) {
    varden <- andel_df[[berakningar$taljare[i]]] / andel_df[[berakningar$namnare[i]]]
    varden[!is.finite(varden)] <- NA   # division med noll
    andel_df[[berakningar$namn[i]]] <- varden
  }
  
  andel_df |>
    dplyr::select(PERIOD, LAN, KOM, dplyr::all_of(berakningar$namn)) |>
    dplyr::arrange(PERIOD, LAN, KOM)
}

#' Laddar ned en av Arbetsförmedlingens filer och beräknar andelar. Filens rubrikrader (t.ex.
#' åldersintervall) läggs i attributet "rubrik".
#' @noRd
intern_af_hamta_andel_url <- function(url) {
  tmpfil <- tempfile(fileext = ".xlsx")
  on.exit(unlink(tmpfil), add = TRUE)
  
  tryCatch(
    curl::curl_download(url, tmpfil),
    error = function(e) {
      stop("Kunde inte ladda ned Excelfilen från Arbetsförmedlingen:\n", url, "\n",
           "Ursprungligt fel: ", conditionMessage(e), call. = FALSE)
    })
  
  df <- intern_af_berakna_andelar(tmpfil, cache_num = 1)
  
  # Rubrikraderna överst i bladet med andelar (används i diagramförklaringen)
  rubrik <- tryCatch({
    alla_blad <- readxl::excel_sheets(tmpfil)
    blad_andel <- alla_blad[stringr::str_detect(tolower(alla_blad), "andel")][1]
    if (is.na(blad_andel)) stop("Hittade inget blad som matchar 'andel'")
    
    rader <- readxl::read_excel(tmpfil, range = "A1:A2", col_names = FALSE, sheet = blad_andel) |>
      dplyr::pull(1) |>
      as.character()
    rader[!is.na(rader)]
  }, error = function(e) character(0))
  
  attr(df, "rubrik") <- rubrik
  df
}

#' Slår ihop äldre och nyare serie: den äldre till och med cutoff, den nyare därefter
#' @noRd
intern_af_kombinera_serier <- function(old_df, new_df, cutoff = "2022-12") {
  dplyr::bind_rows(old_df |> dplyr::filter(PERIOD <= cutoff),
                   new_df |> dplyr::filter(PERIOD > cutoff)) |>
    dplyr::arrange(PERIOD, LAN, KOM)
}
