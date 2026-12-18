# Sökindexet och hjälptextvisningen bygger på den delade "utforska"-byggsatsen i rdverktyg (se
# rdverktyg::utforska_index() m.fl.) - gemensam med t.ex. rdhamtadatas motsvarande gadget, i stället
# för att dupliceras här.

#' Sök bland diagramfunktionerna i katalogen
#'
#' Söker igenom titel, beskrivning och parameterdokumentation för alla diagramfunktioner i paketet
#' (samma text som `?funktionsnamn` visar) och returnerar de som matchar. Sökningen är
#' skiftlägesokänslig och matchar delsträngar var som helst i dokumentationen - inte bara i
#' funktionsnamnet.
#'
#' @param sokord Ett eller flera sökord. Om flera ord anges måste alla matcha (var och en som
#'   delsträng någonstans i funktionens dokumentation, i valfri ordning och på valfri plats).
#' @param forcera_omladdning Om `TRUE` byggs sökindexet om från paketets `.Rd`-filer igen, i stället
#'   för att återanvända den cachade versionen från föregående anrop i samma session.
#' @param funktionsnamn_lagg_i_urklippshanteraren Om `TRUE` (standard) läggs de matchande
#'   funktionsnamnen (en per rad) i urklippshanteraren, så de är redo att klistras in. Kräver paketet
#'   `clipr` (`install.packages("clipr")`) - om det inte finns installerat, eller ingen
#'   urklippshanterare är tillgänglig, hoppas kopieringen bara tyst över. Standardvärdet styrs av
#'   `options(rddiagramkatalog.kopiera_funktionsnamn = ...)`, så man kan stänga av det permanent
#'   (t.ex. i sin `.Rprofile`) utan att behöva ange parametern vid varje anrop:
#'   `options(rddiagramkatalog.kopiera_funktionsnamn = FALSE)`.
#'
#' @return En `data.frame` med kolumnerna `funktion` och `titel`, en rad per matchande funktion.
#'   Skriv `?funktionsnamn` för att läsa mer om en specifik funktion, eller
#'   `diagramkatalog_utforska()` för att söka och fylla i parametrar i ett grafiskt gränssnitt.
#' @examples
#' \dontrun{
#' sok_diagram("arbetslöshet")
#' sok_diagram(c("scb", "kön"))
#' sok_diagram("gini", funktionsnamn_lagg_i_urklippshanteraren = FALSE)
#' }
#' @export
sok_diagram <- function(sokord, forcera_omladdning = FALSE,
                         funktionsnamn_lagg_i_urklippshanteraren = getOption("rddiagramkatalog.kopiera_funktionsnamn", TRUE)) {
  index <- rdverktyg::utforska_index_cached("rddiagramkatalog", "^(diag_|karta_gg_|karta_lf_)", forcera_omladdning)
  matchar <- Reduce(`&`, lapply(sokord, function(ord) {
    grepl(ord, index$sokbar_text, ignore.case = TRUE)
  }))
  resultat <- index[matchar, c("funktion", "titel")]
  rownames(resultat) <- NULL

  if (funktionsnamn_lagg_i_urklippshanteraren && nrow(resultat) > 0) {
    rdverktyg::utforska_kopiera_till_urklipp(resultat$funktion)
  }

  resultat
}
