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
# Databastabell (sekretess-databasen, schema adminshiny), en rad per app:
#
#   CREATE TABLE adminshiny.sasongspynt (
#     app_namn        text PRIMARY KEY,
#     sasong          text NOT NULL DEFAULT 'ingen',
#     figur           text,
#     ljusslinga_tema text,
#     standard_pa     boolean NOT NULL DEFAULT false
#   );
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
    figur = c("cykel", "buss", "lastbil", "bil", "raket",
             "gang_knyte", "gang_sack", "gang_lykta", "gang_portfolj",
             "gang_bok", "gang_platta", "gang_pepparkakshus", "gang_ingen"),
    namn = c("Cyklande tomte", "Buss", "Lastbil", "Bil", "Raket",
            "Tomte med knyte (bebis)", "Tomte med gåvosäck", "Tomte med lykta",
            "Tomte med portfölj", "Tomte med bok", "Tomte med pekplatta",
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
                      farger = c("#158daf", "#8edded", "#ffd378", "#158daf", "#b6f0fd"))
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

#' Hämta en apps säsongsinställning
#'
#' @param app_namn Appens eget namn, utan server-suffix (t.ex. `"brott"`).
#'
#' @return En lista med `sasong`, `figur`, `ljusslinga_tema`, `standard_pa`,
#'   eller `NULL` om appen saknar en inställning eller databasen inte går
#'   att nå.
#' @export
hamta_sasongsinstallning <- function(app_namn) {
  tryCatch({
    con <- shiny_uppkoppling_las(db_name = "sekretess", db_user = "shiny_las_sekretess")
    if (is.null(con)) return(NULL)
    on.exit(DBI::dbDisconnect(con), add = TRUE)
    rad <- DBI::dbGetQuery(con, "
      SELECT sasong, figur, ljusslinga_tema, standard_pa
      FROM adminshiny.sasongspynt
      WHERE app_namn = $1
    ", params = list(app_namn))
    if (nrow(rad) == 0) return(NULL)
    as.list(rad[1, ])
  }, error = function(e) {
    warning("hamta_sasongsinstallning: kunde inte läsa inställning för '", app_namn,
            "': ", conditionMessage(e))
    NULL
  })
}

#' Spara en apps säsongsinställning
#'
#' Skriver (eller uppdaterar) appens rad i inställningstabellen. Tänkt att
#' anropas från Adminportalen, inte från en app själv.
#'
#' @param app_namn Appens eget namn, utan server-suffix.
#' @param sasong En giltig säsongsnyckel (se [sasongspynt_giltiga_sasonger()]),
#'   eller `"ingen"` för att stänga av.
#' @param figur En giltig figurnyckel för den säsongen (se
#'   [sasongspynt_figurer()]), eller `NA`/`NULL` om `sasong = "ingen"`.
#' @param ljusslinga_tema Ett giltigt tema-namn för säsongen (se
#'   [sasongspynt_ljusteman()]), eller `NA`/`NULL` för standardfärgerna.
#' @param standard_pa Om pyntet ska vara på från start för en besökare som
#'   inte gjort något eget val (annars väntar det på att besökaren klickar
#'   på knappen).
#'
#' @return `TRUE`, osynligt.
#' @export
sasongspynt_spara_installning <- function(app_namn, sasong, figur = NA, ljusslinga_tema = NA,
                                          standard_pa = FALSE) {
  con <- shiny_uppkoppling_skriv(db_name = "sekretess", db_user = "shiny_skriv_sekretess")
  if (is.null(con)) stop("Kunde inte ansluta till databasen (skriv).", call. = FALSE)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbExecute(con, "
    INSERT INTO adminshiny.sasongspynt (app_namn, sasong, figur, ljusslinga_tema, standard_pa)
    VALUES ($1, $2, $3, $4, $5)
    ON CONFLICT (app_namn) DO UPDATE SET
      sasong = EXCLUDED.sasong,
      figur = EXCLUDED.figur,
      ljusslinga_tema = EXCLUDED.ljusslinga_tema,
      standard_pa = EXCLUDED.standard_pa
  ", params = list(app_namn, sasong, figur, ljusslinga_tema, isTRUE(standard_pa)))
  invisible(TRUE)
}

#' Säsongspynt för en Shiny-app, styrt från Adminportalen
#'
#' Ersätter ett direkt anrop till [julspecial()] (eller en framtida
#' säsongsmotor): läser appens inställning från databasen och dispatchar till
#' rätt motor. Lägg till i `ui.R`, inuti `fluidPage(...)`:
#' `sasongspynt(app_namn = "befolkning")` - inga fler argument, allt styrs
#' från Adminportalen.
#'
#' Saknas en inställning, är säsongen `"ingen"`, eller går databasen inte att
#' nå, visas inget alls - appen fungerar som vanligt.
#'
#' @param app_namn Appens eget namn, utan server-suffix (t.ex. `"brott"`).
#'
#' @return UI-taggar, eller `NULL`.
#' @export
sasongspynt <- function(app_namn) {
  installning <- hamta_sasongsinstallning(app_namn)
  if (is.null(installning) || is.null(installning$sasong) ||
      !nzchar(installning$sasong) || installning$sasong == "ingen") {
    return(invisible(NULL))
  }

  farger <- NULL
  if (!is.null(installning$ljusslinga_tema) && !is.na(installning$ljusslinga_tema) &&
      nzchar(installning$ljusslinga_tema)) {
    tema <- sasongspynt_ljusteman(installning$sasong)[[installning$ljusslinga_tema]]
    farger <- tema$farger
  }

  if (installning$sasong == "jul") {
    args <- list(figur = installning$figur, aktiv = jul_period(),
                 startar_pa = isTRUE(installning$standard_pa))
    if (!is.null(farger)) args$ljus_farger <- farger
    return(do.call(julspecial, args))
  }

  warning("sasongspynt: okänd säsong '", installning$sasong, "' för app '", app_namn, "'.")
  invisible(NULL)
}
