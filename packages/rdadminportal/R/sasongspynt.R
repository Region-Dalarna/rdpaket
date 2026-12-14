# Säsongspynt (jul, senare t.ex. påsk) - vilken säsong/figur/ljusslinge-tema
# varje app visar PER SERVER, och om det ska vara på från start (samma
# uppdelning som Ikon/Beskrivning/Exkludering nedan). Motorn och katalogen
# över giltiga värden ligger i rdshinyappar (sasongspynt_giltiga_sasonger(),
# sasongspynt_figurer(), sasongspynt_ljusteman()) - den här filen validerar
# mot de listorna och skriver till adminshiny.sasongspynt (se
# adminportal/setup/skapa_sasongspynt_tabell.sql). Appen själv läser sin
# inställning direkt via rdshinyappar::sasongspynt() (som känner av sin egen
# server automatiskt), utan att behöva det här paketet.
#
# Datumfönstret för NÄR en säsong visas är en separat, global tabell
# (adminshiny.sasongspynt_perioder, en rad per säsong - INTE per app/server,
# se adminportal/setup/skapa_sasongspynt_perioder_tabell.sql), redigerad med
# funktionerna nedan och läst av rdshinyappar::sasongspynt_aktiv(). Själva
# katalogen över VILKA säsonger/figurer som finns (namn, taggar) förblir
# kod i rdshinyappar - bara datumen är databasdata, för att aldrig riskera
# att en figur kopplas till en säsong den inte är byggd för.

#' Lista aktuella säsongspynt-inställningar för en server
#'
#' @param target `"publik"` eller `"intern"`.
#' @return En `data.frame` med `app_namn`, `sasong`, `figur`,
#'   `ljusslinga_tema`, `standard_pa`, `andrad_av`, `andrad_tid`.
#' @export
sasongspynt_lista <- function(target = c("publik", "intern")) {
  target <- intern_validera_target(match.arg(target))
  con <- intern_con_las(); on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbGetQuery(con, "
    SELECT app_namn, sasong, figur, ljusslinga_tema, standard_pa, andrad_av, andrad_tid
    FROM adminshiny.sasongspynt
    WHERE server = $1
    ORDER BY app_namn
  ", params = list(target))
}

# Kastar ett begripligt fel om sasong/figur/tema inte finns i rdshinyappars
# kataloger - oavsett vad UI:t skickar in, ska en trasig appstart aldrig
# kunna orsakas härifrån.
intern_validera_sasongspynt <- function(sasong, figur, ljusslinga_tema) {
  if (identical(sasong, "ingen")) return(invisible(TRUE))

  giltiga_sasonger <- rdshinyappar::sasongspynt_giltiga_sasonger()$sasong
  if (!isTRUE(sasong %in% giltiga_sasonger)) {
    stop("Ogiltig sasong: '", sasong, "'. Giltiga värden: ",
         paste(c("ingen", giltiga_sasonger), collapse = ", "), call. = FALSE)
  }

  giltiga_figurer <- rdshinyappar::sasongspynt_figurer(sasong)$figur
  if (is.na(figur) || !isTRUE(figur %in% giltiga_figurer)) {
    stop("Ogiltig figur '", figur, "' för säsongen '", sasong, "'. Giltiga värden: ",
         paste(giltiga_figurer, collapse = ", "), call. = FALSE)
  }

  if (!is.na(ljusslinga_tema) && nzchar(ljusslinga_tema)) {
    giltiga_teman <- names(rdshinyappar::sasongspynt_ljusteman(sasong))
    if (!isTRUE(ljusslinga_tema %in% giltiga_teman)) {
      stop("Ogiltigt ljusslinge-tema '", ljusslinga_tema, "' för säsongen '", sasong,
           "'. Giltiga värden: ", paste(giltiga_teman, collapse = ", "), call. = FALSE)
    }
  }
  invisible(TRUE)
}

#' Lista alla säsongers datumfönster
#'
#' Till skillnad från [sasongspynt_lista()] är det här INTE per app eller
#' server - en säsongs datumfönster (t.ex. "jul = 1 dec-6 jan") är samma för
#' alla appar, så det finns bara en rad per säsong totalt.
#'
#' @return En `data.frame` med `sasong`, `start_manad`, `start_dag`,
#'   `slut_manad`, `slut_dag`, `andrad_av`, `andrad_tid` - en rad per säsong
#'   som har ett inställt fönster.
#' @export
sasongspynt_period_lista <- function() {
  con <- intern_con_las(); on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbGetQuery(con, "
    SELECT sasong, start_manad, start_dag, slut_manad, slut_dag, andrad_av, andrad_tid
    FROM adminshiny.sasongspynt_perioder
    ORDER BY sasong
  ")
}

# Kastar ett begripligt fel om indata är orimlig - en trasig period ska aldrig kunna
# smygas in och sedan ge ett förvirrande resultat i sasongspynt_aktiv().
intern_validera_sasongspynt_period <- function(sasong, start_manad, start_dag, slut_manad, slut_dag) {
  giltiga_sasonger <- rdshinyappar::sasongspynt_giltiga_sasonger()$sasong
  if (!isTRUE(sasong %in% giltiga_sasonger)) {
    stop("Ogiltig sasong: '", sasong, "'. Giltiga värden: ",
         paste(giltiga_sasonger, collapse = ", "), call. = FALSE)
  }
  manader <- c(start_manad, slut_manad)
  if (!all(manader %in% 1:12)) {
    stop("start_manad/slut_manad måste vara 1-12.", call. = FALSE)
  }
  dagar <- c(start_dag, slut_dag)
  if (!all(dagar %in% 1:31)) {
    stop("start_dag/slut_dag måste vara 1-31.", call. = FALSE)
  }
  invisible(TRUE)
}

#' Sätt (eller ändra) en säsongs datumfönster
#'
#' Datumfönstret (dag+månad, återkommande varje år - inget årtal) avgör NÄR
#' säsongen visas, oavsett vad som är valt per app i [sasongspynt_koppla()] -
#' se [rdshinyappar::sasongspynt_aktiv()] som läser det här.
#'
#' @param sasong En giltig säsongsnyckel (se
#'   [rdshinyappar::sasongspynt_giltiga_sasonger()]).
#' @param start_manad,start_dag Första dagen säsongen visas (1-12, 1-31).
#' @param slut_manad,slut_dag Sista dagen säsongen visas. Går fönstret över
#'   årsskiftet (som jul: december-januari), ange bara det slutdatum som
#'   hamnar i det NYA året - funktionen hanterar själva årsskiftet.
#' @param andrad_av Valfri identifierare (loggas i DB).
#'
#' @return Osynligt `TRUE`.
#' @export
sasongspynt_period_satt <- function(sasong, start_manad, start_dag, slut_manad, slut_dag,
                                    andrad_av = NA_character_) {
  intern_validera_sasongspynt_period(sasong, start_manad, start_dag, slut_manad, slut_dag)

  con <- intern_con_skriv(); on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbExecute(con, "
    INSERT INTO adminshiny.sasongspynt_perioder
      (sasong, start_manad, start_dag, slut_manad, slut_dag, andrad_av, andrad_tid)
    VALUES ($1, $2, $3, $4, $5, $6, now())
    ON CONFLICT (sasong) DO UPDATE SET
      start_manad = EXCLUDED.start_manad,
      start_dag = EXCLUDED.start_dag,
      slut_manad = EXCLUDED.slut_manad,
      slut_dag = EXCLUDED.slut_dag,
      andrad_av = EXCLUDED.andrad_av,
      andrad_tid = now()
  ", params = list(sasong, as.integer(start_manad), as.integer(start_dag),
                   as.integer(slut_manad), as.integer(slut_dag), andrad_av))
  invisible(TRUE)
}

#' Ta bort en säsongs datumfönster
#'
#' Säsongen visas därefter aldrig (oavsett datum) förrän ett nytt fönster
#' sätts med [sasongspynt_period_satt()] - samma feltoleranta "hellre visa
#' inget än fel sak"-princip som resten av säsongspyntet.
#'
#' @param sasong En säsongsnyckel.
#'
#' @return Osynligt `TRUE`.
#' @export
sasongspynt_period_ta_bort <- function(sasong) {
  con <- intern_con_skriv(); on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbExecute(con, "DELETE FROM adminshiny.sasongspynt_perioder WHERE sasong = $1",
                 params = list(sasong))
  invisible(TRUE)
}

#' Sätt (eller ändra) en apps säsongspynt
#'
#' Validerar `sasong`/`figur`/`ljusslinga_tema` mot rdshinyappars kataloger
#' innan den skriver - en ogiltig kombination ger ett tydligt fel direkt i
#' Adminportalen istället för att tyst strula när appen sedan startar om.
#'
#' @param target `"publik"` eller `"intern"`.
#' @param app_namn Appens eget namn, utan server-suffix (t.ex. `"brott"`).
#' @param sasong En giltig säsongsnyckel (se
#'   [rdshinyappar::sasongspynt_giltiga_sasonger()]), eller `"ingen"` för att
#'   stänga av. `figur`/`ljusslinga_tema` ignoreras (sparas som `NA`) när
#'   `sasong = "ingen"`.
#' @param figur En giltig figurnyckel för den säsongen (se
#'   [rdshinyappar::sasongspynt_figurer()]).
#' @param ljusslinga_tema Ett giltigt tema-namn för säsongen (se
#'   [rdshinyappar::sasongspynt_ljusteman()]), eller `NA` för motorns
#'   standardfärger.
#' @param standard_pa Om pyntet ska vara på från start för en besökare som
#'   inte gjort något eget val (annars väntar det på att besökaren klickar
#'   på knappen nere i hörnet).
#' @param andrad_av Valfri identifierare (loggas i DB).
#'
#' @return Osynligt `TRUE`.
#' @export
sasongspynt_koppla <- function(target = c("publik", "intern"), app_namn, sasong,
                               figur = NA_character_, ljusslinga_tema = NA_character_,
                               standard_pa = FALSE, andrad_av = NA_character_) {
  target <- intern_validera_target(match.arg(target))
  intern_validera_namn(app_namn)
  stopifnot(is.character(sasong), length(sasong) == 1, nzchar(sasong))
  intern_validera_sasongspynt(sasong, figur, ljusslinga_tema)

  if (identical(sasong, "ingen")) {
    figur <- NA_character_
    ljusslinga_tema <- NA_character_
  }

  con <- intern_con_skriv(); on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbExecute(con, "
    INSERT INTO adminshiny.sasongspynt (app_namn, server, sasong, figur, ljusslinga_tema, standard_pa, andrad_av, andrad_tid)
    VALUES ($1, $2, $3, $4, $5, $6, $7, now())
    ON CONFLICT (app_namn, server) DO UPDATE SET
      sasong = EXCLUDED.sasong,
      figur = EXCLUDED.figur,
      ljusslinga_tema = EXCLUDED.ljusslinga_tema,
      standard_pa = EXCLUDED.standard_pa,
      andrad_av = EXCLUDED.andrad_av,
      andrad_tid = now()
  ", params = list(app_namn, target, sasong, figur, ljusslinga_tema, isTRUE(standard_pa), andrad_av))

  invisible(TRUE)
}
