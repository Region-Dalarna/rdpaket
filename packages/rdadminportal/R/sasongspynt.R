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
#' En app kan ha flera rader (en per säsong den är kopplad till).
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
    ORDER BY app_namn, sasong
  ", params = list(target))
}

# Kastar ett begripligt fel om sasong/figur/tema inte finns i rdshinyappars
# kataloger - oavsett vad UI:t skickar in, ska en trasig appstart aldrig
# kunna orsakas härifrån.
intern_validera_sasongspynt <- function(sasong, figur, ljusslinga_tema) {
  giltiga_sasonger <- rdshinyappar::sasongspynt_giltiga_sasonger()$sasong
  if (!isTRUE(sasong %in% giltiga_sasonger)) {
    stop("Ogiltig sasong: '", sasong, "'. Giltiga värden: ",
         paste(giltiga_sasonger, collapse = ", "), call. = FALSE)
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

# ---- Överlappskontroll mellan säsongers datumfönster ----------------------------------------
#
# Två säsongers fönster FÅR inte överlappa (annars vet sasongspynt_aktiv() inte vilken som
# gäller) - det här blocket upptäcker ett överlapp innan det sparas, och beräknar om det går
# att lösa genom att klippa EN kant av ett av fönstren (det vanliga, ofarliga misstaget: ett
# par dagars slarv i gränsen mellan två säsonger). Går det INTE att lösa med ett enda klipp
# (det ena fönstret helt inneslutet i det andra) returneras NA för den kanten - då blockeras
# sparandet istället för att gissa.
#
# All datumaritmetik görs mot ett FAST skottår (2024, DUMMY_AR) - bara för att 29 feb alltid
# ska gå att representera. Året i resultatet struntar vi sedan helt i; bara month()/mday()
# läses tillbaka.

DUMMY_AR <- 2024L

# Alla dagar (Date-vektor, DUMMY_AR) ett fönster täcker - hanterar wrap över årsskiftet exakt
# som rdshinyappar::intern_periodfonster_aktiv() avgör wrap (start > slut som "dag-på-året"-tal).
intern_periodfonster_dagar <- function(start_manad, start_dag, slut_manad, slut_dag) {
  md <- function(m, d) as.integer(m) * 100L + as.integer(d)
  start_md <- md(start_manad, start_dag)
  slut_md  <- md(slut_manad, slut_dag)
  start_datum <- as.Date(sprintf("%d-%02d-%02d", DUMMY_AR, as.integer(start_manad), as.integer(start_dag)))
  slut_datum  <- as.Date(sprintf("%d-%02d-%02d", DUMMY_AR, as.integer(slut_manad), as.integer(slut_dag)))
  if (start_md <= slut_md) {
    seq(start_datum, slut_datum, by = "day")
  } else {
    c(seq(start_datum, as.Date(sprintf("%d-12-31", DUMMY_AR)), by = "day"),
      seq(as.Date(sprintf("%d-01-01", DUMMY_AR)), slut_datum, by = "day"))
  }
}

# Overlappande dagar mellan två fönster, eller NULL om inget overlapp. a/b: listor med
# start_manad/start_dag/slut_manad/slut_dag.
#
# VIKTIGT: resultatet är INTE sorterat (sort() skulle förstöra ordningen för ett overlapp som
# själv går över årsskiftet, t.ex. 20 dec-6 jan - januaridatum är numeriskt MINDRE än
# decemberdatum i samma dummyår, så sort()/min()/max() skulle då peka ut fel dagar som
# "först"/"sist"). Ordningen följer istället dagar_a - som redan är kronologiskt korrekt
# konstruerad av intern_periodfonster_dagar() - så resultatets FÖRSTA element är overlappets
# kronologiskt första dag och SISTA element dess kronologiskt sista, oavsett årsskifte.
intern_perioder_overlapp <- function(a, b) {
  dagar_a <- intern_periodfonster_dagar(a$start_manad, a$start_dag, a$slut_manad, a$slut_dag)
  dagar_b <- intern_periodfonster_dagar(b$start_manad, b$start_dag, b$slut_manad, b$slut_dag)
  gemensamma <- intersect(dagar_a, dagar_b)
  if (length(gemensamma) == 0) return(NULL)
  gemensamma
}

# Sitter overlappet i EN kant av ramens fönster (går då att lösa med ett enda klipp)? Returnerar
# "start"/"slut", eller NA om overlappet INTE rör någon kant rent - antingen för att det sitter
# mitt inne i ramen (måste klippas i två bitar - olösbart med en enda start/slut-kolumn), eller
# för att ramen är helt innesluten i overlappet (ramen skulle försvinna helt, inte bara krympa).
intern_perioder_overlapp_kant <- function(ram, overlapp) {
  dagar_ram <- intern_periodfonster_dagar(ram$start_manad, ram$start_dag, ram$slut_manad, ram$slut_dag)
  har_start <- dagar_ram[1] %in% overlapp
  har_slut  <- dagar_ram[length(dagar_ram)] %in% overlapp
  if (har_start && har_slut) return(NA_character_)
  if (har_slut) return("slut")
  if (har_start) return("start")
  NA_character_
}

#' Kolla om ett föreslaget datumfönster överlappar någon annan säsongs fönster
#'
#' Jämför mot alla redan sparade fönster (utom säsongens eget, om den redan
#' hade ett) via [sasongspynt_period_lista()]. Tänkt att köras INNAN
#' [sasongspynt_period_satt()] - sparar man ett överlappande fönster ändå vet
#' [rdshinyappar::sasongspynt_aktiv()] inte vilken säsong som gäller den dag
#' överlappet infaller (den vinner då som står först i
#' [rdshinyappar::sasongspynt_giltiga_sasonger()] - ett skyddsnät, inte en
#' lösning).
#'
#' @param sasong Säsongen det föreslagna fönstret gäller (jämförs aldrig mot
#'   sig själv).
#' @param start_manad,start_dag,slut_manad,slut_dag Det föreslagna fönstret.
#'
#' @return `NULL` om inget överlapp hittades, annars en lista:
#'   - `mot_sasong`: den andra säsongens nyckel.
#'   - `overlapp_dagar`: en `Date`-vektor med de överlappande dagarna.
#'   - `kant_befintlig`: `"start"`/`"slut"` om den ANDRA säsongens fönster
#'     kan krympas för att lösa överlappet (se [sasongspynt_period_krymp()]),
#'     annars `NA`.
#'   - `kant_ny`: samma sak, fast för DET FÖRESLAGNA fönstret.
#'   - Är både `kant_befintlig` och `kant_ny` `NA` är överlappet olösbart med
#'     ett enda klipp (ena fönstret helt inneslutet i det andra) - sparandet
#'     bör blockeras.
#' @export
sasongspynt_period_overlapp <- function(sasong, start_manad, start_dag, slut_manad, slut_dag) {
  alla <- sasongspynt_period_lista()
  alla <- alla[alla$sasong != sasong, , drop = FALSE]
  if (nrow(alla) == 0) return(NULL)

  ny <- list(start_manad = start_manad, start_dag = start_dag,
            slut_manad = slut_manad, slut_dag = slut_dag)

  for (i in seq_len(nrow(alla))) {
    befintlig <- list(start_manad = alla$start_manad[i], start_dag = alla$start_dag[i],
                      slut_manad = alla$slut_manad[i], slut_dag = alla$slut_dag[i])
    overlapp <- intern_perioder_overlapp(ny, befintlig)
    if (!is.null(overlapp)) {
      return(list(
        mot_sasong      = alla$sasong[i],
        overlapp_dagar  = overlapp,
        kant_befintlig  = intern_perioder_overlapp_kant(befintlig, overlapp),
        kant_ny         = intern_perioder_overlapp_kant(ny, overlapp)
      ))
    }
  }
  NULL
}

#' Krymp ett datumfönster så det inte längre täcker givna dagar
#'
#' Används efter [sasongspynt_period_overlapp()] hittat ett överlapp som går
#' att lösa i en kant (`kant_befintlig`/`kant_ny` inte `NA`) - flyttar bara
#' den berörda kanten, resten av fönstret är oförändrat.
#'
#' @param start_manad,start_dag,slut_manad,slut_dag Fönstret som ska krympas.
#' @param overlapp_dagar Dagarna (i konstruktionsordning - INTE sorterade)
#'   som ska tas bort, från [sasongspynt_period_overlapp()].
#' @param kant `"start"` eller `"slut"` - vilken kant av DET HÄR fönstret
#'   overlappet satt i.
#'
#' @return En lista med `start_manad`, `start_dag`, `slut_manad`, `slut_dag`
#'   för det krympta fönstret.
#' @export
sasongspynt_period_krymp <- function(start_manad, start_dag, slut_manad, slut_dag,
                                     overlapp_dagar, kant) {
  stopifnot(kant %in% c("start", "slut"))
  # INTE min()/max() - overlapp_dagar är bara korrekt kronologiskt ordnad (se
  # intern_perioder_overlapp()), inte numeriskt sorterad, om overlappet själv går över
  # årsskiftet (då är ett januari-datum numeriskt mindre än ett decemberdatum i samma dummyår).
  if (identical(kant, "slut")) {
    ny_slut <- overlapp_dagar[1] - 1
    list(start_manad = as.integer(start_manad), start_dag = as.integer(start_dag),
        slut_manad = as.integer(format(ny_slut, "%m")), slut_dag = as.integer(format(ny_slut, "%d")))
  } else {
    ny_start <- overlapp_dagar[length(overlapp_dagar)] + 1
    list(start_manad = as.integer(format(ny_start, "%m")), start_dag = as.integer(format(ny_start, "%d")),
        slut_manad = as.integer(slut_manad), slut_dag = as.integer(slut_dag))
  }
}

#' Koppla (eller ändra) en apps säsongspynt för EN säsong
#'
#' En app kan vara kopplad till flera säsonger samtidigt - det här anropet
#' sätter/ändrar bara den namngivna säsongens koppling, och rör inte appens
#' övriga säsonger. Validerar `sasong`/`figur`/`ljusslinga_tema` mot
#' rdshinyappars kataloger innan den skriver - en ogiltig kombination ger
#' ett tydligt fel direkt i Adminportalen istället för att tyst strula när
#' appen sedan startar om.
#'
#' @param target `"publik"` eller `"intern"`.
#' @param app_namn Appens eget namn, utan server-suffix (t.ex. `"brott"`).
#' @param sasong En giltig säsongsnyckel (se
#'   [rdshinyappar::sasongspynt_giltiga_sasonger()]). Vill du koppla bort
#'   appen från en säsong, använd [sasongspynt_koppla_bort()] istället -
#'   det finns ingen `"ingen"`-sentinel längre.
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

  con <- intern_con_skriv(); on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbExecute(con, "
    INSERT INTO adminshiny.sasongspynt (app_namn, server, sasong, figur, ljusslinga_tema, standard_pa, andrad_av, andrad_tid)
    VALUES ($1, $2, $3, $4, $5, $6, $7, now())
    ON CONFLICT (app_namn, server, sasong) DO UPDATE SET
      figur = EXCLUDED.figur,
      ljusslinga_tema = EXCLUDED.ljusslinga_tema,
      standard_pa = EXCLUDED.standard_pa,
      andrad_av = EXCLUDED.andrad_av,
      andrad_tid = now()
  ", params = list(app_namn, target, sasong, figur, ljusslinga_tema, isTRUE(standard_pa), andrad_av))

  invisible(TRUE)
}

#' Koppla bort en app från en säsong
#'
#' Tar bort appens koppling till EN namngiven säsong - rör inte appens
#' övriga säsonger. Är det appens sista säsong visas inget säsongspynt alls
#' för den, precis som för en app som aldrig kopplats till någon säsong.
#'
#' @param target `"publik"` eller `"intern"`.
#' @param app_namn Appens eget namn, utan server-suffix.
#' @param sasong Säsongsnyckeln att koppla bort.
#' @param andrad_av Valfri identifierare (loggas inte här, men parametern
#'   finns för symmetri med [sasongspynt_koppla()] och framtida loggning).
#'
#' @return Osynligt `TRUE`.
#' @export
sasongspynt_koppla_bort <- function(target = c("publik", "intern"), app_namn, sasong,
                                    andrad_av = NA_character_) {
  target <- intern_validera_target(match.arg(target))
  intern_validera_namn(app_namn)
  con <- intern_con_skriv(); on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbExecute(con, "
    DELETE FROM adminshiny.sasongspynt WHERE app_namn = $1 AND server = $2 AND sasong = $3
  ", params = list(app_namn, target, sasong))
  invisible(TRUE)
}
