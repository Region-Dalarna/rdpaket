# =============================================================================
# Säsongspynt - den centrala styrningen ovanpå julspecial() (och, senare,
# fler säsongsmotorer). Tanken är att själva ritkoden (motorn + katalogen av
# figurer/rekvisita) ALLTID ligger här i rdshinyappar, medan VILKEN säsong
# och VILKEN figur en viss app använder - samt om den ska synas från start -
# är ren data som sköts från Adminportalen, utan kodändring eller omdeploy.
#
# Varje app byter sitt tidigare, hårdkodade anrop:
#   julspecial(figur = "gang_knyte")
# mot:
#   sasongspynt(app_namn = "befolkning")
# och allt övrigt (vilken säsong, vilken figur, vilket ljusslinge-tema, om
# den ska vara på från start) läses då från databasen.
#
# Databastabell (sekretess-databasen, schema adminshiny), en rad per app, SERVER
# OCH SÄSONG (en app kan vara kopplad till flera säsonger samtidigt, t.ex. jul
# OCH påsk - datumfönstren avgör vilken som faktiskt syns) - se
# adminportal/setup/skapa_sasongspynt_tabell.sql och migrera_sasongspynt_flera_sasonger.sql
# för den faktiska DDL:n. sasongspynt() känner av vilken server den körs på själv
# (precis som skapa_telemetry() redan gör), så anropet i ui.R behöver aldrig ange servern.
# Läsningen här (hamta_sasongsinstallningar(), och sasongspynt() som appen
# anropar) är avsiktligt fristående från rdadminportal - en app ska aldrig
# behöva paketet som kör Adminportalen bara för att visa sitt eget pynt.
# Skrivsidan (sasongspynt_koppla() m.fl., som Adminportalen använder för att
# ändra inställningen) ligger i rdadminportal istället, tillsammans med
# motsvarande funktioner för landningssidans beskrivningar/ikoner/exkludering.
#
# Saknas appen i tabellen, eller går databasen inte att nå, visas inget
# säsongspynt alls - samma feltoleranta mönster som skapa_telemetry().
# =============================================================================

#' Giltiga säsonger för säsongspynt
#'
#' Enda stället en ny säsong behöver registreras i kod. Adminportalens
#' säsongsväljare byggs från den här listan, så den behöver aldrig ändras
#' för hand när en ny säsong tillkommer.
#'
#' @return En `data.frame` med `sasong` (nyckel, t.ex. `"jul"`) och `namn`
#'   (visningsnamn, t.ex. `"Jul"`).
#' @export
sasongspynt_giltiga_sasonger <- function() {
  data.frame(
    sasong = c("jul"),
    namn   = c("Jul"),
    stringsAsFactors = FALSE
  )
}

#' Katalog över figurer/rekvisita för säsongspynt
#'
#' Varje figur är taggad med vilken/vilka säsonger den hör till - de allra
#' flesta hör till precis en säsong (grundkaraktären, t.ex. tomten, byts
#' normalt helt mellan säsonger), men en enstaka rekvisita kan i undantagsfall
#' vara återanvändbar mellan flera.
#'
#' @param sasong Om satt: returnera bara figurer taggade för den säsongen.
#'   `NULL` (standard) returnerar hela katalogen.
#'
#' @return En `data.frame` med `figur` (nyckel, t.ex. `"gang_knyte"`), `namn`
#'   (visningsnamn) och `sasonger` (en lista med en teckenvektor per rad).
#' @export
sasongspynt_figurer <- function(sasong = NULL) {
  figurer <- data.frame(
    figur = c("cykel", "buss", "lastbil", "bil", "raket", "foretag",
             "gang_knyte", "gang_sack", "gang_lykta", "gang_portfolj",
             "gang_bok", "gang_platta", "gang_pepparkakshus", "gang_ingen"),
    namn = c("Cyklande tomte", "Tomte i kollektivtrafiken", "Lastbil", "Tomte lokala ekonomier",
            "Tomte BRP+", "Tomte företag",
            "Tomte med barnvagn", "Tomte med pengasäck", "Tomtepolis med ficklampa",
            "Tomte med portfölj", "Tomten tar studenten", "Tomte digital",
            "Tomte med pepparkakshus", "Tomte utan rekvisita"),
    stringsAsFactors = FALSE
  )
  figurer$sasonger <- I(rep(list("jul"), nrow(figurer)))

  if (!is.null(sasong)) {
    traff <- vapply(figurer$sasonger, function(s) sasong %in% s, logical(1))
    figurer <- figurer[traff, , drop = FALSE]
    rownames(figurer) <- NULL
  }
  figurer
}

#' Namngivna ljusslinge-teman för säsongspynt
#'
#' Adminportalen låter dig välja ett namngivet tema istället för att skriva
#' in hex-färger för hand - det går inte att skriva en ogiltig färg.
#'
#' @param sasong Om satt: returnera bara teman för den säsongen (en namngiven
#'   lista). `NULL` (standard) returnerar alla säsongers teman.
#'
#' @return En namngiven lista. Varje tema har `namn` och `farger` (en
#'   teckenvektor med hex-färger).
#' @export
sasongspynt_ljusteman <- function(sasong = NULL) {
  teman <- list(
    jul = list(
      standard = list(namn = "Standard (röd/guld/blå/grön/rosa)",
                      farger = c("#c8102e", "#ffd378", "#8edded", "#54b798", "#f8aab6")),
      polis    = list(namn = "Polis (rött/blått)",
                      farger = c("#c8102e", "#158daf")),
      guld     = list(namn = "Guld",
                      farger = c("#ffd378", "#f3b94d", "#c8102e", "#ffd378", "#f3b94d")),
      bla      = list(namn = "Blått",
                      farger = c("#158daf", "#8edded", "#ffd378", "#158daf", "#b6f0fd")),
      rymd     = list(namn = "Rymd (ljusblått/rosa)",
                      farger = c("#8edded", "#b6f0fd", "#c8102e", "#ffd378"))
    )
  )
  if (is.null(sasong)) return(teman)
  teman[[sasong]] %||% list()
}

`%||%` <- function(a, b) if (is.null(a)) b else a

#' Förhandsgranskningsbild för en figur
#'
#' En redan genererad, stillastående bild (en bildruta) av figuren - för
#' Adminportalens figurväljare, så man ser vad man väljer istället för att
#' bara läsa ett namn som `"gang_knyte"`.
#'
#' @param figur Figurnyckel, t.ex. `"gang_knyte"` (se [sasongspynt_figurer()]).
#'
#' @return Sökväg till en PNG-fil (med transparent bakgrund), eller `NA` om
#'   figuren saknar förhandsgranskning.
#' @export
sasongspynt_forhandsgranskning <- function(figur) {
  sokvag <- system.file("sasongspynt-forhandsgranskning", paste0(figur, ".png"),
                        package = "rdshinyappar")
  if (!nzchar(sokvag) || !file.exists(sokvag)) return(NA_character_)
  sokvag
}

#' Generera en förhandsgranskningsbild för en figur
#'
#' Utvecklarverktyg - körs ALDRIG i en Shiny-app, bara av dig när en figur
#' läggs till eller ritas om. Kör [julspecial()]s egen ritkod i en headless
#' Chrome (via `chromote`) och sparar en stillbild av figuren som en
#' genomskinlig PNG, till samma mapp [sasongspynt_forhandsgranskning()]
#' läser ifrån - så bilden garanterat visar exakt vad motorn faktiskt ritar,
#' inte en handgjord approximation.
#'
#' Kräver en lokalt installerad Chrome eller Chromium, samt paketen
#' `chromote` och `magick`.
#'
#' @param figur En giltig figurnyckel (se [sasongspynt_figurer()]).
#' @param mapp Mapp att spara PNG:n i. Standard: paketets egna
#'   `inst/sasongspynt-forhandsgranskning/` - källträdet om paketet är laddat
#'   med `pkgload::load_all()`/`devtools::load_all()`, annars den redan
#'   installerade kopian (skriv då till källträdet istället och installera
#'   om paketet för att få med den nya bilden).
#'
#' @return Osynligt sökvägen till den sparade PNG:n.
#' @export
sasongspynt_generera_forhandsgranskning <- function(figur,
                                                     mapp = system.file("sasongspynt-forhandsgranskning",
                                                                        package = "rdshinyappar")) {
  if (!requireNamespace("chromote", quietly = TRUE) || !requireNamespace("magick", quietly = TRUE)) {
    cli::cli_abort(c(
      "Paketen {.pkg chromote} och {.pkg magick} krävs.",
      "i" = "Kräver dessutom en lokalt installerad Chrome eller Chromium."
    ))
  }
  stopifnot(is.character(figur), length(figur) == 1, nzchar(figur))
  if (!nzchar(mapp) || !dir.exists(mapp)) {
    cli::cli_abort("Hittar inte mappen {.path {mapp}}.")
  }

  html <- as.character(julspecial(figur = figur, aktiv = TRUE, forhandsgranskning = TRUE))
  sida <- paste0("<!DOCTYPE html><html><head><meta charset='utf-8'></head><body>", html, "</body></html>")
  fil_html <- tempfile(fileext = ".html")
  writeLines(sida, fil_html)
  on.exit(unlink(fil_html), add = TRUE)

  b <- chromote::ChromoteSession$new()
  on.exit(b$close(), add = TRUE)
  # Genomskinlig bakgrund i skärmdumpen - annars komponeras sidan mot vitt.
  b$Emulation$setDefaultBackgroundColorOverride(color = list(r = 0, g = 0, b = 0, a = 0))
  b$Page$navigate(paste0("file://", fil_html), wait_ = TRUE)

  finns <- FALSE
  for (i in 1:20) {
    finns <- tryCatch(
      isTRUE(b$Runtime$evaluate("!!document.getElementById('rd-forhandsgranskning')")$result$value),
      error = function(e) FALSE
    )
    if (finns) break
    Sys.sleep(0.1)
  }
  if (!isTRUE(finns)) {
    cli::cli_abort("Canvasen renderades aldrig för {.val {figur}} - kontrollera att figuren finns.")
  }

  fil_png <- file.path(mapp, paste0(figur, ".png"))
  b$screenshot(filename = fil_png, selector = "#rd-forhandsgranskning", show = FALSE)

  # Scenfigurer ritas på en bred canvas (innehållets position varierar per scen) - beskär
  # bort den genomskinliga marginalen. Vanliga figurer är redan exakt en sprite-ruta stora,
  # så beskärningen gör då ingenting.
  bild <- magick::image_trim(magick::image_read(fil_png))
  magick::image_write(bild, fil_png)

  cli::cli_alert_success("Förhandsgranskning för {.val {figur}} sparad: {.path {fil_png}}")
  invisible(fil_png)
}

#' Vilken server kör vi på? ("intern"/"publik"), utifrån värdnamnet - samma
#' knep som [skapa_telemetry()] redan använder. `NA` och en varning om
#' värdnamnet inte känns igen.
#' @noRd
intern_sasongspynt_server <- function() {
  vardnamn <- Sys.info()[["nodename"]]
  if (grepl("^RP0003", vardnamn)) return("intern")
  if (grepl("^wfalmitvs978", vardnamn)) return("publik")
  warning("intern_sasongspynt_server: okänt värdnamn '", vardnamn,
          "' - kan inte avgöra server. Inget säsongspynt visas.")
  NA_character_
}

#' Hämta en apps säsongsinställningar
#'
#' En app kan vara kopplad till FLERA säsonger samtidigt (t.ex. jul OCH påsk,
#' var och en med sin egen figur) - det är datumfönstren ([sasongspynt_aktiv()])
#' som avgör vilken av dem som faktiskt visas just nu, inte den här funktionen.
#'
#' @param app_namn Appens eget namn, utan server-suffix (t.ex. `"brott"`).
#' @param server `"intern"` eller `"publik"`. Standard: avgörs automatiskt
#'   från värdnamnet (samma som [skapa_telemetry()] använder) - behöver i
#'   praktiken bara anges uttryckligen vid test.
#'
#' @return En `data.frame` med `sasong`, `figur`, `ljusslinga_tema`,
#'   `standard_pa` - en rad per säsong appen är kopplad till. Noll rader
#'   (INTE `NULL`) om appen inte är kopplad till någon säsong. `NULL` bara om
#'   servern inte kunde avgöras, eller databasen inte går att nå.
#' @export
hamta_sasongsinstallningar <- function(app_namn, server = intern_sasongspynt_server()) {
  if (is.na(server)) return(NULL)
  tryCatch({
    con <- shiny_uppkoppling_las(db_name = "sekretess", db_user = "shiny_las_sekretess")
    if (is.null(con)) return(NULL)
    on.exit(DBI::dbDisconnect(con), add = TRUE)
    DBI::dbGetQuery(con, "
      SELECT sasong, figur, ljusslinga_tema, standard_pa
      FROM adminshiny.sasongspynt
      WHERE app_namn = $1 AND server = $2
    ", params = list(app_namn, server))
  }, error = function(e) {
    warning("hamta_sasongsinstallningar: kunde inte läsa inställningar för '", app_namn,
            "' (", server, "): ", conditionMessage(e))
    NULL
  })
}

#' Hämta en säsongs aktiva datumfönster
#'
#' Datumfönstret (dag+månad, återkommande varje år - inget årtal) sätts från
#' Adminportalen och gäller samma för alla appar - det är samma svar på "är
#' det jul?" oavsett vilken app som frågar.
#'
#' @param sasong En säsongsnyckel (se [sasongspynt_giltiga_sasonger()]).
#'
#' @return En lista med `start_manad`, `start_dag`, `slut_manad`, `slut_dag`,
#'   eller `NULL` om säsongen saknar ett inställt fönster, eller databasen
#'   inte går att nå.
#' @export
hamta_sasongsperiod <- function(sasong) {
  tryCatch({
    con <- shiny_uppkoppling_las(db_name = "sekretess", db_user = "shiny_las_sekretess")
    if (is.null(con)) return(NULL)
    on.exit(DBI::dbDisconnect(con), add = TRUE)
    rad <- DBI::dbGetQuery(con, "
      SELECT start_manad, start_dag, slut_manad, slut_dag
      FROM adminshiny.sasongspynt_perioder
      WHERE sasong = $1
    ", params = list(sasong))
    if (nrow(rad) == 0) return(NULL)
    as.list(rad[1, ])
  }, error = function(e) {
    warning("hamta_sasongsperiod: kunde inte läsa period för '", sasong, "': ", conditionMessage(e))
    NULL
  })
}

# Ren datumlogik (ingen DB) - testbar för sig. Hanterar fönster som går över
# årsskiftet (t.ex. 1 dec - 6 jan: start > slut som "dag-på-året"-tal).
intern_periodfonster_aktiv <- function(start_manad, start_dag, slut_manad, slut_dag, datum) {
  md <- function(m, d) as.integer(m) * 100L + as.integer(d)
  idag  <- md(format(datum, "%m"), format(datum, "%d"))
  start <- md(start_manad, start_dag)
  slut  <- md(slut_manad, slut_dag)

  if (start <= slut) {
    idag >= start && idag <= slut
  } else {
    idag >= start || idag <= slut
  }
}

#' Är en säsong aktiv just nu?
#'
#' Generisk ersättning för säsongsspecifika `*_period()`-funktioner (som
#' [jul_period()]): läser datumfönstret från Adminportalen (se
#' [hamta_sasongsperiod()]) istället för att ha det hårdkodat, så ett nytt
#' fönster - eller en helt ny säsong - kan ställas in utan kodändring eller
#' omdeploy. Det är den här funktionen [sasongspynt()] använder internt.
#'
#' @param sasong En säsongsnyckel.
#' @param datum Datum att testa. Standard: dagens datum.
#'
#' @return `TRUE`/`FALSE`. `FALSE` om säsongen saknar ett inställt fönster,
#'   eller databasen inte går att nå - samma feltoleranta mönster som resten
#'   av säsongspyntet.
#' @export
sasongspynt_aktiv <- function(sasong, datum = Sys.Date()) {
  period <- hamta_sasongsperiod(sasong)
  if (is.null(period)) return(FALSE)
  intern_periodfonster_aktiv(period$start_manad, period$start_dag,
                             period$slut_manad, period$slut_dag, datum)
}

# Ren logik (ingen DB) - testbar för sig. Flera samtidigt aktiva säsonger (ska inte kunna hända -
# Adminportalen förhindrar överlappande datumfönster, se
# rdadminportal::sasongspynt_period_overlapp() - men om det ändå sker): vinnaren är den som
# står FÖRST i kodordningen (sasongspynt_giltiga_sasonger()s radordning), tyst och
# förutsägbart, så appen aldrig kraschar av en administrationsmiss.
intern_sasong_prioritetsordning <- function(sasonger_som_ar_aktiva, kodordning) {
  sasonger_som_ar_aktiva[order(match(sasonger_som_ar_aktiva, kodordning))]
}

# Av appens kopplade säsonger (en rad per säsong, se hamta_sasongsinstallningar()): vilken, om
# någon, är aktiv just nu?
intern_valj_aktiv_sasong <- function(installningar, app_namn) {
  if (nrow(installningar) == 0) return(NULL)
  ar_aktiv <- vapply(installningar$sasong, sasongspynt_aktiv, logical(1))
  aktiva <- installningar[ar_aktiv, , drop = FALSE]
  if (nrow(aktiva) == 0) return(NULL)
  if (nrow(aktiva) == 1) return(as.list(aktiva[1, ]))

  ordning <- intern_sasong_prioritetsordning(aktiva$sasong, sasongspynt_giltiga_sasonger()$sasong)
  warning("sasongspynt: flera säsonger aktiva samtidigt för '", app_namn, "' (",
          paste(aktiva$sasong, collapse = ", "), ") - visar '", ordning[1], "'.")
  as.list(aktiva[aktiva$sasong == ordning[1], , drop = FALSE][1, ])
}

#' Säsongspynt för en Shiny-app, styrt från Adminportalen
#'
#' Ersätter ett direkt anrop till [julspecial()] (eller en framtida
#' säsongsmotor): läser appens kopplade säsonger från databasen, väljer den
#' vars datumfönster är aktivt just nu, och dispatchar till rätt motor. Lägg
#' till i `ui.R`, inuti `fluidPage(...)`: `sasongspynt(app_namn = "befolkning")`
#' - inga fler argument, allt styrs från Adminportalen.
#'
#' En app kan vara kopplad till flera säsonger (t.ex. jul och påsk, var och en
#' med sin egen figur) - det är bara den vars datumfönster faktiskt är aktivt
#' som visas, se [sasongspynt_aktiv()].
#'
#' Saknas en koppling, inget av appens kopplade säsongers datumfönster är
#' aktivt just nu, eller databasen inte går att nå, visas inget alls - appen
#' fungerar som vanligt.
#'
#' @param app_namn Appens eget namn, utan server-suffix (t.ex. `"brott"`).
#'
#' @return UI-taggar, eller `NULL`.
#' @export
sasongspynt <- function(app_namn) {
  installningar <- hamta_sasongsinstallningar(app_namn)
  if (is.null(installningar)) return(invisible(NULL))
  installning <- intern_valj_aktiv_sasong(installningar, app_namn)
  if (is.null(installning)) return(invisible(NULL))

  farger <- NULL
  if (!is.null(installning$ljusslinga_tema) && !is.na(installning$ljusslinga_tema) &&
      nzchar(installning$ljusslinga_tema)) {
    tema <- sasongspynt_ljusteman(installning$sasong)[[installning$ljusslinga_tema]]
    farger <- tema$farger
  }

  if (installning$sasong == "jul") {
    args <- list(figur = installning$figur, aktiv = TRUE,
                 startar_pa = isTRUE(installning$standard_pa))
    if (!is.null(farger)) args$ljus_farger <- farger
    return(do.call(julspecial, args))
  }

  warning("sasongspynt: okänd säsong '", installning$sasong, "' för app '", app_namn, "'.")
  invisible(NULL)
}
