# Starta om en apps R-process utan att deploya om koden - samma sista steg
# som shiny_deploy.sh redan gör (touch restart.txt, en inbyggd Shiny Server-
# konvention: startar om just den appens process vid nästa anrop, utan att
# störa pågående sessioner eller andra appar). Används för att en ändrad
# inställning (t.ex. säsongspynt) ska synas för nya besökare utan en
# fullständig omdeploy.

# Lokal omstart (körs på "intern" direkt, "publik" via lyssnarens kommandokö
# - se KOMMANDO_HANDLERS$starta_om_app i adminportal_lyssnare.R, serverdrift).
# Adminportalens egen process har redan skrivrättighet i /srv/shiny-server
# (samma som intern_ta_bort_fil()/intern_ta_bort_mapp() redan utnyttjar för
# target = "intern") - inget sudo-anrop behövs.
intern_starta_om_app <- function(app, shiny_rot = "/srv/shiny-server") {
  intern_validera_namn(app)
  mapp <- file.path(shiny_rot, app)
  if (!dir.exists(mapp)) stop("Appen finns inte på servern: ", mapp, call. = FALSE)
  if (!file.create(file.path(mapp, "restart.txt"))) {
    stop("Kunde inte skriva restart.txt för '", app, "' - kontrollera filrättigheter.", call. = FALSE)
  }
  invisible(TRUE)
}

#' Starta om en apps R-process
#'
#' @param target `"publik"` eller `"intern"`.
#' @param app Appens mappnamn under `/srv/shiny-server/`.
#' @param andrad_av Valfri identifierare (loggas i DB, bara `"publik"`).
#'
#' @return Osynligt `TRUE`.
#' @export
starta_om_app <- function(target = c("publik", "intern"), app, andrad_av = NA_character_) {
  target <- intern_validera_target(match.arg(target))
  intern_validera_namn(app)

  if (target == "intern") {
    intern_starta_om_app(app)
    message("Appen '", app, "' startas om (intern) - klar inom några sekunder.")
  } else {
    con <- intern_con_skriv(); on.exit(DBI::dbDisconnect(con), add = TRUE)
    DBI::dbExecute(con, "
      INSERT INTO adminshiny.kommando (server, typ, payload, skapad_av)
      VALUES ('publik', 'starta_om_app', $1, $2)",
      params = list(jsonlite::toJSON(list(app = app), auto_unbox = TRUE), andrad_av))
    message("Omstart av '", app, "' köad (publik) - klar inom några sekunder.")
  }
  invisible(TRUE)
}
