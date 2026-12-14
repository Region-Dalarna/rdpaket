# Funktioner för schemalagda körningar: ett masterskript läser textfiler med
# skriptsökvägar ("skriptgrupper"), kör dem med loggning och kan sedan skicka
# en rapport till Teams (se teams.R). Allt som funktionerna behöver skickas in
# som parametrar; inga globala variabler läses eller skrivs.

#' Skriv en tidsstämplad rad till en statuslogg
#'
#' Nya rader läggs sist i filen utan att tidigare loggning skrivs över. Används
#' för att dokumentera när varje underskript startar, blir klart eller får ett
#' fel.
#'
#' @param text Texten som ska loggas.
#' @param statuslogg Sökväg till statusloggen. Filen skapas om den saknas,
#'   men mappen måste finnas.
#'
#' @return `NULL`, osynligt.
#' @export
schema_skriv_statuslogg <- function(text, statuslogg) {
  cat(
    format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
    " | ",
    text,
    "\n",
    file = statuslogg,
    append = TRUE,
    sep = ""
  )
  invisible(NULL)
}

# Skriver till statusloggen men låter aldrig loggningen stoppa en körning:
# misslyckas skrivningen (t.ex. saknad mapp) blir det bara ett meddelande.
schema_logga_forsiktigt <- function(text, statuslogg) {
  if (is.null(statuslogg)) return(invisible(NULL))
  tryCatch(
    suppressWarnings(schema_skriv_statuslogg(text, statuslogg)),
    error = function(e) {
      message("\u26a0\ufe0f Kunde inte skriva till statusloggen: ", conditionMessage(e))
    }
  )
  invisible(NULL)
}

# Hämtar en URL till en lokal fil med curl. (Base R:s libcurl-anslutningar, som
# source() använder för URL:er, ger SSL-fel i vissa miljöer; paketet curl fungerar.)
schema_hamta_url <- function(url, mal) {
  curl::curl_download(url, mal, quiet = TRUE)
}

# source() som klarar URL:er: en URL hämtas med curl till en tillfällig fil som
# körs och sedan städas bort. Allt annat går till base::source() som vanligt.
schema_source <- function(fil, encoding = "UTF-8", ...) {
  if (is.character(fil) && length(fil) == 1 && grepl("^https?://", fil)) {
    tmp <- tempfile(fileext = ".R")
    on.exit(unlink(tmp), add = TRUE)
    tryCatch(
      schema_hamta_url(fil, tmp),
      error = function(e) {
        stop("Kunde inte h\u00e4mta ", fil, ": ", conditionMessage(e), call. = FALSE)
      }
    )
    fil <- tmp
  }
  base::source(fil, encoding = encoding, ...)
}

# Skapar den source() som skripten ser i sin miljö, så att även deras egna
# source()-anrop mot URL:er fungerar oberoende av .Rprofile. local = TRUE betyder
# anroparens miljö (inte denna funktions), som i base::source().
schema_skapa_source <- function() {
  function(file, encoding = "UTF-8", local = FALSE, ...) {
    if (isTRUE(local)) local <- parent.frame()
    schema_source(file, encoding = encoding, local = local, ...)
  }
}

#' Kör skript från en textfil
#'
#' Läser en textfil där varje rad är en sökväg till ett R-skript (lokalt eller
#' en URL, t.ex. på GitHub), följd av valfria argument separerade med
#' blanksteg. Varje skript körs med [source()] i en egen miljö där argumenten
#' finns i objektet `argv` (en teckenvektor, tom om inga argument anges). URL:er
#' hämtas med curl (base R:s `source()` ger SSL-fel i vissa miljöer), och skripten
#' får en egen `source()` med samma stöd för URL:er, oberoende av `.Rprofile`.
#' Kommentarer (`#` och allt efter) och tomma rader ignoreras. Ett fel i ett
#' skript stoppar inte körningen utan registreras, och nästa rad körs.
#'
#' Om `statuslogg` anges skrivs raderna `STARTAR`, `KLAR` och `FEL` till
#' loggen efter varje händelse. Stoppas hela R-processen (t.ex. av
#' Aktivitetsschemaläggaren) finns därför en `STARTAR`-rad men ingen
#' motsvarande `KLAR`-rad.
#'
#' @param txtfil Sökväg till textfilen. Dess filnamn (utan mapp) anges som
#'   `korningsmapp` i resultatet och i loggen.
#' @param statuslogg Sökväg till statusloggen, eller `NULL` (standard) för ingen
#'   statuslogg.
#'
#' @return En lista med `fel` och `ok` (listor med ett element per skript),
#'   `antal_filer`, `antal_ok` och `antal_fel`. Varje element har `filnamn`,
#'   `sokvag`, `kortid_sek`, `korningsmapp` samt `kortid_min` (ok) eller
#'   `felmeddelande` (fel). Saknas textfilen ges ett meddelande och ett tomt
#'   resultat.
#' @seealso [schema_kor_grupp()], [schema_sammanfatta()]
#' @examples
#' \dontrun{
#' schema_kor_textfil("g:/skript/schemalagda_skript/varje_vecka.txt",
#'                    statuslogg = "g:/skript/schemalagda_skript/loggfiler/status.txt")
#' }
#' @export
schema_kor_textfil <- function(txtfil, statuslogg = NULL) {
  if (!file.exists(txtfil)) {
    message("\u26a0\ufe0f Ingen textfil med skript hittades: ", txtfil)
    return(list(fel = list(), ok = list(), antal_filer = 0, antal_ok = 0, antal_fel = 0))
  }

  rader <- readLines(txtfil, warn = FALSE)
  rader <- trimws(sub("#.*", "", rader))   # ta bort kommentarer och blanktecken
  rader <- rader[rader != ""]              # ta bort tomma rader

  grupp <- basename(txtfil)

  kor_en_rad <- function(rad) {
    delar <- strsplit(rad, "\\s+")[[1]]
    fil <- delar[1]                                              # första delen = sökväg
    argv <- if (length(delar) > 1) delar[-1] else character(0)   # resten = argument
    message("\u25b6\ufe0f K\u00f6r: ", rad)
    start_tid <- Sys.time()
    sek_sedan_start <- function() round(as.numeric(difftime(Sys.time(), start_tid, units = "secs")), 1)

    tryCatch({
      local_env <- list2env(list(argv = argv, source = schema_skapa_source()), parent = globalenv())
      schema_logga_forsiktigt(paste("STARTAR", paste0("[", grupp, "]"), fil), statuslogg)
      schema_source(fil, encoding = "UTF-8", local = local_env)
      schema_logga_forsiktigt(paste("KLAR", paste0("[", grupp, "]"), fil), statuslogg)
      tid <- sek_sedan_start()
      message("\u2705 Klar: ", basename(fil), " (", tid, " sek)")
      list(
        filnamn = basename(fil),
        sokvag = fil,
        kortid_sek = tid,
        kortid_min = tid / 60,
        korningsmapp = grupp
      )
    }, error = function(e) {
      schema_logga_forsiktigt(
        paste("FEL", paste0("[", grupp, "]"), fil, "|", conditionMessage(e)),
        statuslogg
      )
      tid <- sek_sedan_start()
      message("\u274c Felkod ", conditionMessage(e), " i ", basename(fil))
      list(
        filnamn = basename(fil),
        sokvag = fil,
        kortid_sek = tid,
        felmeddelande = conditionMessage(e),
        korningsmapp = grupp
      )
    })
  }

  resultat <- purrr::map(rader, kor_en_rad)
  ar_fel <- vapply(resultat, function(r) !is.null(r[["felmeddelande"]]), logical(1))

  list(
    fel = resultat[ar_fel],
    ok = resultat[!ar_fel],
    antal_filer = length(rader),
    antal_ok = sum(!ar_fel),
    antal_fel = sum(ar_fel)
  )
}

#' Kör en skriptgrupp
#'
#' En skriptgrupp är en samling skript som körs vid samma tillfälle och som
#' ligger i en textfil `<schema_mapp>/<namn>.txt` (se [schema_kor_textfil()]).
#'
#' Har `forcera` minst ett element körs gruppen bara om `namn` finns i
#' `forcera` (och `villkor` ignoreras). Annars körs gruppen bara om
#' `isTRUE(villkor)`.
#'
#' @param namn Gruppens namn, som också är textfilens namn utan `.txt`.
#' @param villkor `TRUE`/`FALSE`: ska gruppen köras vid det här tillfället?
#' @param schema_mapp Mapp med textfilerna. Får sluta med `/` men behöver inte.
#' @param forcera `NULL` eller en teckenvektor med gruppnamn som ska köras
#'   oavsett villkor (t.ex. från kommandoraden).
#' @param statuslogg Sökväg till statusloggen, eller `NULL` för ingen.
#'
#' @return Resultatet från [schema_kor_textfil()] med `kord_grupp = namn`
#'   tillagt, eller `NULL` om gruppen inte ska köras.
#' @seealso [schema_sammanfatta()]
#' @examples
#' \dontrun{
#' korschema <- c(varje_dag = TRUE, varje_vecka = FALSE)
#' resultat <- purrr::imap(
#'   korschema,
#'   ~ schema_kor_grupp(.y, .x, schema_mapp = "g:/skript/schemalagda_skript/")
#' )
#' }
#' @export
schema_kor_grupp <- function(namn, villkor, schema_mapp, forcera = NULL, statuslogg = NULL) {
  if (length(forcera) > 0) {
    if (!(namn %in% forcera)) return(NULL)
  } else {
    if (!isTRUE(villkor)) return(NULL)
  }

  txtfil <- paste0(sub("/+$", "", schema_mapp), "/", namn, ".txt")
  res <- schema_kor_textfil(txtfil, statuslogg = statuslogg)
  res$kord_grupp <- namn
  res
}

#' Sammanfatta resultat från flera skriptgrupper
#'
#' @param resultat En lista med resultat från [schema_kor_grupp()]. `NULL`
#'   (grupper som inte kördes) filtreras bort.
#'
#' @return En lista med `alla_fel` och `alla_ok` (listor med ett element per
#'   skript), `korda_grupper` (teckenvektor), `antal_ok`, `antal_fel` och
#'   `antal_filer`. Sammanfattningen kan skickas till
#'   [teams_skicka_rapport()].
#' @examples
#' grupp <- list(
#'   fel = list(), antal_filer = 1, antal_ok = 1, antal_fel = 0, kord_grupp = "varje_dag",
#'   ok = list(list(filnamn = "a.R", sokvag = "a.R", kortid_sek = 1,
#'                  kortid_min = 1 / 60, korningsmapp = "varje_dag.txt"))
#' )
#' schema_sammanfatta(list(grupp, NULL))
#' @export
schema_sammanfatta <- function(resultat) {
  resultat <- purrr::compact(resultat)
  # Plattar ut en nivå: lista av listor av element -> lista av element
  plocka <- function(falt) unname(unlist(purrr::map(resultat, falt), recursive = FALSE)) %||% list()

  alla_fel <- plocka("fel")
  alla_ok  <- plocka("ok")

  list(
    alla_fel = alla_fel,
    alla_ok = alla_ok,
    korda_grupper = as.character(unlist(purrr::map(resultat, "kord_grupp"))),
    antal_ok = length(alla_ok),
    antal_fel = length(alla_fel),
    antal_filer = sum(unlist(purrr::map(resultat, "antal_filer")))
  )
}

#' Formatera en loggrad för ett skriptresultat
#'
#' Visar ✅ eller ❌, körningsmapp, filnamn, sökväg, körtid (minuter om minst
#' en minut, annars sekunder) och eventuellt felmeddelande.
#'
#' @param x Ett element ur `ok` eller `fel` i resultatet från
#'   [schema_kor_textfil()].
#' @param ok `TRUE` för lyckade körningar, `FALSE` för fel (då tas
#'   felmeddelandet med).
#'
#' @return En textsträng.
#' @examples
#' x <- list(filnamn = "a.R", sokvag = "g:/skript/a.R", kortid_sek = 90,
#'           kortid_min = 1.5, korningsmapp = "varje_dag.txt")
#' schema_formatera_lograd(x, ok = TRUE)
#' @export
schema_formatera_lograd <- function(x, ok = TRUE) {
  ikon <- if (ok) "\u2705" else "\u274c"
  msg  <- if (!ok && !is.null(x[["felmeddelande"]])) paste0(": ", x[["felmeddelande"]]) else ""

  tid_text <- if (!is.null(x[["kortid_min"]]) && x[["kortid_min"]] >= 1) {
    paste0(round(x[["kortid_min"]], 1), " min")
  } else {
    paste0(x[["kortid_sek"]], " sek")
  }

  paste0(
    ikon, " [", x[["korningsmapp"]] %||% "", "] ", x[["filnamn"]] %||% "", " ",
    "(", x[["sokvag"]] %||% "", ") - ", tid_text, msg
  )
}
