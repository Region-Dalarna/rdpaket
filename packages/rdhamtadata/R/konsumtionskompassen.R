# Funktioner för att hämta data från Konsumtionskompassen
# (https://konsumtionskompassen.se), ett SvelteKit-baserat verktyg från
# Stockholm Environment Institute (SEI) som visar konsumtionsbaserade
# utsläpp per capita för Sveriges kommuner, län och riket.
#
# Datat ligger inbäddat i varje sidas <script>-tagg som en JavaScript-literal
# (SvelteKit-hydreringsdata), inte i något separat JSON-API. Literalen läses
# här av en liten parser skriven i R (konsumtionskompassen_tolka_js()), så
# ingen JavaScript körs och V8-paketet behövs inte. Parsern stoppar med fel
# om den möter något den inte känner igen.
#
# Strukturen på sajten:
#   - Varje länssida (t.ex. /dalarna) innehåller tre saker: rikets totaler
#     ("sweden"), alla 21 läns totaler ("countylist") och kommundetaljer
#     ENDAST för det egna länet ("munilist").
#   - En sidhämtning ger alltså riket och alla län. Bara kommundata kräver
#     att respektive läns sida hämtas.
#   - Kommunkoder har fyra siffror och de två första är länskoden, så vilka
#     länssidor som behövs kan härledas ur en lista med kommunkoder.

#' @importFrom rlang .data .env
NULL

KONSUMTIONSKOMPASSEN_URL <- "https://konsumtionskompassen.se"

# --- Parser för sidans data (ingen JavaScript körs) --------------------------
# Datat är en JavaScript-literal: objekt med citationstecken-lösa nycklar,
# arrayer, tal, strängar, null/true/false och, för upprepade objekt, ett litet
# omslag av formen
#     (function(a){ a["2019"]=5999.7; ...; return {...} }(Object.create(null)))
# I stället för att köra det i en JS-motor läses det som text av en liten
# parser som bara förstår exakt de här konstruktionerna:
#   - tokens hittas med ETT reguljärt uttryck; varje tecken som inte ingår i
#     en känd token (utom blanksteg) stoppar tolkningen
#   - enda tillåtna "satser" i omslaget är enkla tilldelningar som
#     a["2019"]=<värde>;  eller  a.nyckel=<värde>;
#   - enda tillåtna "anrop" är  Object.create(null)  och  void 0
# Allt annat (fetch(...), eval(...), loopar, operatorer ...) förstås inte och
# ger fel. Inget utvärderas, så inget kan köras på användarens dator.
#
# Returnerar samma nästlade lista som jsonlite::fromJSON(...,
# simplifyVector = FALSE) skulle ge för motsvarande JSON.
konsumtionskompassen_tolka_js <- function(txt) {
  tok_pat <- paste0(
    "\"(?:[^\"\\\\]|\\\\.)*\"",                                  # sträng
    "|-?(?:[0-9]+(?:\\.[0-9]+)?|\\.[0-9]+)(?:[eE][+-]?[0-9]+)?",  # tal (även ".5")
    "|[A-Za-z_$][A-Za-z0-9_$]*",                                 # identifierare/nyckelord
    "|[{}\\[\\]():,;=.]"                                         # skiljetecken
  )

  # PRESTANDA: arbeta på BYTES (useBytes = TRUE). Texten innehåller icke-ASCII
  # (å, ä, ö) och för sådana UTF-8-strängar räknar R tecken från början av
  # strängen för varje delsträng; med ~100 000 tokens i ~600 kB blir
  # regmatches() kvadratisk (minuter). Byte-positioner slås upp direkt, så det
  # tar ungefär en sekund. Alla tokentecken är ASCII; flerbytetecken finns bara
  # inuti citerade strängar, som mönstret behandlar som vanliga bytes.
  m       <- gregexpr(tok_pat, txt, perl = TRUE, useBytes = TRUE)
  tokens  <- regmatches(txt, m)[[1]]
  Encoding(tokens) <- "UTF-8"                        # regmatches() märker dem "bytes"
  between <- regmatches(txt, m, invert = TRUE)[[1]]  # texten före token k = between[k]
  n   <- length(tokens)
  pos <- 1L
  vars <- new.env(parent = emptyenv())

  fail <- function(msg) {
    stop("Kunde inte tolka datat (", msg, "). Sidans struktur kan ha ändrats.",
         call. = FALSE)
  }
  peek <- function(k = 0L) if (pos + k <= n) tokens[pos + k] else ""
  advance <- function() {
    if (pos > n) fail("oväntat slut på datat")
    t <- tokens[pos]
    pos <<- pos + 1L
    t
  }
  expect <- function(x) {
    t <- advance()
    if (!identical(t, x)) fail(paste0("förväntade '", x, "' men fann '", t, "'"))
    invisible(t)
  }
  tomt_objekt <- function() structure(list(), names = character(0))
  ta_bort_citat <- function(t) {
    s <- substr(t, 2L, nchar(t) - 1L)
    if (grepl("\\", s, fixed = TRUE)) s <- jsonlite::fromJSON(t)  # sällsynt: escape-tecken
    s
  }
  till_tal <- function(t) {
    x <- as.numeric(t)
    if (!grepl("[.eE]", t) && abs(x) < .Machine$integer.max) as.integer(x) else x
  }

  tolka_varde <- function() {
    t <- peek()
    if (t == "{") return(tolka_objekt())
    if (t == "[") return(tolka_array())
    if (t == "(") return(tolka_funktionsanrop())
    if (startsWith(t, "\"")) { advance(); return(ta_bort_citat(t)) }
    if (grepl("^-?(?:[0-9]|\\.[0-9])", t, perl = TRUE)) { advance(); return(till_tal(t)) }
    if (t == "true")  { advance(); return(TRUE) }
    if (t == "false") { advance(); return(FALSE) }
    if (t == "null")  { advance(); return(NULL) }
    if (t %in% c("undefined", "NaN")) { advance(); return(NA) }
    if (t == "Infinity") { advance(); return(Inf) }
    if (t == "void") { advance(); tolka_varde(); return(NA) }
    if (t == "Array" && peek(1L) == "(") {            # Array(5): förstorlekssatt array, fylls senare
      advance(); advance()
      len <- advance()
      if (!grepl("^[0-9]+$", len)) fail("ogiltig arraylängd")
      expect(")")
      return(vector("list", as.integer(len)))         # onamngiven lista med NULL
    }
    if (t == "Object" && peek(1L) == "." && peek(2L) == "create") {
      advance(); advance(); advance()
      expect("("); expect("null"); expect(")")
      return(tomt_objekt())
    }
    if (grepl("^[A-Za-z_$]", t) && exists(t, envir = vars, inherits = FALSE)) {
      advance()
      return(get(t, envir = vars, inherits = FALSE))
    }
    fail(paste0("oväntat element '", t, "'"))
  }

  tolka_objekt <- function() {
    expect("{")
    ut <- list()
    nycklar <- character(0)
    while (peek() != "}") {
      kt <- advance()
      nyckel <- if (startsWith(kt, "\"")) ta_bort_citat(kt) else kt
      expect(":")
      v <- tolka_varde()
      ut[length(ut) + 1L] <- list(v)
      nycklar <- c(nycklar, nyckel)
      if (peek() == ",") advance() else if (peek() != "}") fail("saknar ',' eller '}'")
    }
    expect("}")
    names(ut) <- nycklar
    ut
  }

  tolka_array <- function() {
    expect("[")
    ut <- list()
    while (peek() != "]") {
      v <- tolka_varde()
      ut[length(ut) + 1L] <- list(v)
      if (peek() == ",") advance() else if (peek() != "]") fail("saknar ',' eller ']'")
    }
    expect("]")
    ut
  }

  tolka_argument <- function() {
    args <- list()
    while (peek() != ")") {
      v <- tolka_varde()
      args[length(args) + 1L] <- list(v)
      if (peek() == ",") advance() else if (peek() != ")") fail("saknar ',' eller ')'")
    }
    args
  }

  # (function(a,b){ a["x"]=...; return <värde> }(args))  eller  (function(a){...})(args)
  tolka_funktionsanrop <- function() {
    expect("("); expect("function"); expect("(")
    parametrar <- character(0)
    while (peek() != ")") {
      parametrar <- c(parametrar, advance())
      if (peek() == ",") advance()
    }
    expect(")")
    if (peek() != "{") fail("förväntade funktionskropp")

    # Hoppa först över kroppen (matcha klamrar på tokennivå) så att argumenten
    # efter den är kända innan kroppen läses.
    kropp_start <- pos
    djup <- 0L
    i <- pos
    repeat {
      if (i > n) fail("funktionskroppen avslutas aldrig")
      tk <- tokens[i]
      if (tk == "{") {
        djup <- djup + 1L
      } else if (tk == "}") {
        djup <- djup - 1L
        if (djup == 0L) break
      }
      i <- i + 1L
    }
    pos <<- i + 1L

    if (peek() == ")") {          # (function(){...})(args)
      advance(); expect("(")
      args <- tolka_argument()
      expect(")")
    } else {                      # (function(){...}(args))
      expect("(")
      args <- tolka_argument()
      expect(")"); expect(")")
    }
    if (length(args) > length(parametrar)) fail("fler argument än parametrar")
    slut_pos <- pos

    # Läs kroppen med parametrarna bundna till sina argument
    nya_vars <- new.env(parent = emptyenv())
    for (k in seq_along(parametrar)) {
      assign(parametrar[k], if (k <= length(args)) args[[k]] else NA, envir = nya_vars)
    }
    sparade <- vars
    vars <<- nya_vars
    pos <<- kropp_start
    expect("{")
    while (peek() != "return") {
      vn <- advance()
      if (!exists(vn, envir = vars, inherits = FALSE)) fail(paste0("okänd variabel '", vn, "'"))
      if (peek() == "[") {
        advance()
        kt <- advance()
        expect("]")
        nyckel_ar_tal <- !startsWith(kt, "\"")
        nyckel <- if (nyckel_ar_tal) kt else ta_bort_citat(kt)
      } else if (peek() == ".") {
        advance()
        nyckel <- advance()
        nyckel_ar_tal <- FALSE
      } else {
        fail("oväntad sats i funktionskroppen")
      }
      expect("=")
      varde <- tolka_varde()
      if (peek() == ";") advance()
      cur <- get(vn, envir = vars, inherits = FALSE)
      if (!is.list(cur)) fail(paste0("'", vn, "' är inte ett objekt eller en lista"))
      if (nyckel_ar_tal && is.null(names(cur))) {
        cur[as.integer(nyckel) + 1L] <- list(varde)     # arrayindex (0-baserat i JS)
      } else {
        cur[nyckel] <- list(varde)
      }
      assign(vn, cur, envir = vars)
    }
    expect("return")
    varde <- tolka_varde()
    if (peek() == ";") advance()
    expect("}")
    vars <<- sparade
    pos <<- slut_pos
    varde
  }

  resultat <- tolka_varde()

  # Allt som förbrukats måste ha varit kända tokens + blanksteg
  forbrukat <- pos - 1L
  # (useBytes = TRUE eftersom `between` är bytemärkt, se ovan)
  luckor <- gsub("[ \t\r\n]+", "", between[seq_len(forbrukat)], useBytes = TRUE)
  if (forbrukat < 1L || any(nzchar(luckor))) {
    fail("tecken som inte känns igen")
  }
  resultat
}


# --- Hämta och tolka en sida -------------------------------------------------
# Hämtar sidans HTML, hittar <script>-taggen som innehåller "kit.start",
# klipper ut dataarrayen efter "data: [" och läser den med
# konsumtionskompassen_tolka_js(). Returnerar den nästlade listan.
konsumtionskompassen_hamta_sida <- function(url) {
  svar <- httr2::req_perform(httr2::request(url))
  html <- httr2::resp_body_string(svar)
  sida <- rvest::read_html(html)

  # Välj SvelteKit-scriptet på INNEHÅLL, inte position. Sajten har lagt till
  # och ändrat ordning på scripts förut (cookies, analys).
  alla_scripts <- rvest::html_text(rvest::html_elements(sida, "script"))
  idx <- which(grepl("kit.start", alla_scripts, fixed = TRUE))
  if (length(idx) == 0) {
    stop("Hittar inget SvelteKit-datascript på ", url,
         " (inget <script> innehåller 'kit.start'). Sidans struktur kan ha ändrats.",
         call. = FALSE)
  }
  script1 <- alla_scripts[idx[1]]

  m <- regexpr("data:\\s*\\[", script1, perl = TRUE)
  if (m == -1L) {
    stop("Hittade SvelteKit-scriptet på ", url,
         " men inte 'data: [...]'. Sidans struktur kan ha ändrats.", call. = FALSE)
  }
  start <- as.integer(m) + attr(m, "match.length") - 1L   # positionen för "["
  konsumtionskompassen_tolka_js(substr(script1, start, nchar(script1)))
}


# --- Cache -------------------------------------------------------------------
# Enkel cache i minnet så att upprepade anrop i samma R-session inte hämtar en
# sida igen. Töms när sessionen avslutas, eller med
# konsumtionskompassen_rensa_cache().
.konsumtionskompassen_cache <- new.env(parent = emptyenv())

konsumtionskompassen_sida_cachad <- function(url) {
  if (!is.null(.konsumtionskompassen_cache[[url]])) return(.konsumtionskompassen_cache[[url]])
  tolkad <- konsumtionskompassen_hamta_sida(url)
  .konsumtionskompassen_cache[[url]] <- tolkad
  tolkad
}

#' Töm cachen för Konsumtionskompassen
#'
#' [hamta_konsumtionskompassen_data()] sparar hämtade sidor i minnet under
#' R-sessionen. Anropa den här funktionen för att tvinga fram en ny hämtning.
#'
#' @return `NULL`, osynligt.
#' @export
konsumtionskompassen_rensa_cache <- function() {
  rm(list = ls(envir = .konsumtionskompassen_cache), envir = .konsumtionskompassen_cache)
  invisible(NULL)
}


# --- Plocka ut tabeller ur den tolkade sidan ----------------------------------
# Använder exakt (icke-partiell) namnmatchning via names() %in% för att
# undvika R:s partiella matchning med $ (t.ex. "county" mot "countylist").
konsumtionskompassen_ar_tabell <- function(yoy, befolkning, niva, regionkod, region_namn) {
  utslapp <- tibble::tibble(
    niva = niva,
    regionkod = regionkod,
    region_namn = region_namn,
    ar = as.integer(names(yoy)),
    kg_co2e_per_capita = unlist(yoy, use.names = FALSE)
  )
  folk <- tibble::tibble(ar = as.integer(names(befolkning)), befolkning = unlist(befolkning, use.names = FALSE))
  dplyr::left_join(utslapp, folk, by = "ar")
}

konsumtionskompassen_kommun_ar <- function(tolkad) {
  traff <- purrr::keep(tolkad, ~ "munilist" %in% names(.x$data))
  if (length(traff) == 0) {
    stop("Hittar inte 'munilist' i sidans data. Konsumtionskompassens datastruktur kan ha ändrats.",
         call. = FALSE)
  }
  purrr::map_dfr(traff[[1]]$data[["munilist"]], function(m) {
    konsumtionskompassen_ar_tabell(m$yoy, m$population, "kommun", m$code, m$name)
  })
}

konsumtionskompassen_sverige_ar <- function(toppdata) {
  sw <- toppdata$sweden
  konsumtionskompassen_ar_tabell(sw$yoy, sw$population, "land", "00", "Sverige")
}

konsumtionskompassen_lan_ar <- function(toppdata) {
  purrr::map_dfr(toppdata$countylist, function(c) {
    konsumtionskompassen_ar_tabell(c$yoy, c$population, "lan", c$code, c$nicename %||% c$name)
  })
}


#' Hämta konsumtionsbaserade utsläpp per capita (Konsumtionskompassen, SEI)
#'
#' Hämtar konsumtionsbaserade hushållsutsläpp (kg CO2e per capita och år) för
#' riket, län och kommuner från Konsumtionskompassen
#' (<https://konsumtionskompassen.se>), ett verktyg från Stockholm Environment
#' Institute (SEI). Sajten har inget API, så datat läses ur sidornas
#' inbäddade data. Om sajtens uppbyggnad ändras stoppar funktionen med ett
#' tydligt felmeddelande.
#'
#' Riket och alla 21 län hämtas med en sidhämtning. Kommundata kräver att
#' respektive läns sida hämtas: anges kommunkoder hämtas bara de län som
#' behövs, men med `region = "*"` eller kommunnamn hämtas alla 21 länssidor
#' (långsamt första gången). Sidorna cachas under R-sessionen, se
#' [konsumtionskompassen_rensa_cache()].
#'
#' **Licens:** datat är licensierat CC BY-NC-ND 4.0, det vill säga fritt för
#' icke-kommersiellt bruk, oförändrat och med källhänvisning:
#' "Stockholm Environment Institute (SEI), Konsumtionskompassen, 2025". Se
#' <https://konsumtionskompassen.se/om>.
#'
#' @param niva `"alla"` (standard), `"land"`, `"lan"` eller `"kommun"`.
#' @param region `"*"` (standard, allt) eller en vektor med `"00"` (riket),
#'   tvåsiffriga länskoder, fyrsiffriga kommunkoder och/eller regionnamn,
#'   t.ex. `c("00", "20", "2080")` eller `c("Falun", "Borlänge")`.
#' @param ar `"*"` (standard, alla år), en vektor med år, eller `"9999"` för
#'   senaste tillgängliga år.
#' @param visa_framsteg Om `TRUE` visas en förloppsindikator när länssidor
#'   hämtas.
#'
#' @return En `tibble` med kolumnerna `niva`, `regionkod`, `region_namn`, `ar`,
#'   `kg_co2e_per_capita` och `befolkning`.
#' @export
hamta_konsumtionskompassen_data <- function(niva = "alla", region = "*", ar = "*",
                                            visa_framsteg = TRUE) {
  # Skydd mot att `region` skickas positionellt (den hamnar då i `niva`)
  if (length(niva) != 1 || !niva %in% c("land", "lan", "kommun", "alla")) {
    stop(
      "`niva` måste vara ett enda värde: \"land\", \"lan\", \"kommun\" eller \"alla\".\n",
      "Fick: ", paste(utils::head(niva, 5), collapse = ", "),
      if (length(niva) > 1) " ...\n" else "\n",
      "Tips: skicka regionkoder med region = ..., t.ex. hamta_konsumtionskompassen_data(region = region)",
      call. = FALSE
    )
  }

  # En hämtning ger riket och alla 21 län
  topp <- konsumtionskompassen_sida_cachad(paste0(KONSUMTIONSKOMPASSEN_URL, "/dalarna"))
  topp_block <- purrr::keep(topp, ~ "countylist" %in% names(.x$data))
  if (length(topp_block) == 0) {
    stop("Hittar inte 'countylist' i sidans data. Konsumtionskompassens datastruktur kan ha ändrats.",
         call. = FALSE)
  }
  toppdata <- topp_block[[1]]$data

  lan_nyckel <- purrr::map_dfr(toppdata$countylist, function(c) {
    tibble::tibble(slug = c$slug, kod = c$code)
  })

  sverige_df <- konsumtionskompassen_sverige_ar(toppdata)
  lan_df     <- konsumtionskompassen_lan_ar(toppdata)

  # Vilka länssidor behövs för kommundata?
  kommun_df <- tibble::tibble()
  if (niva %in% c("kommun", "alla")) {
    if (identical(region, "*")) {
      slugs <- lan_nyckel$slug
    } else {
      lankoder <- unique(substr(region[nchar(region) == 4], 1, 2))
      if (any(!grepl("^[0-9]+$", region))) {
        # Länet kan inte härledas ur ett namn utan att hämta allt
        slugs <- lan_nyckel$slug
        message("region innehåller namn, inte bara koder - hämtar alla län för att söka på namn (långsammare). Använd regionkod när det går.")
      } else {
        slugs <- lan_nyckel$slug[lan_nyckel$kod %in% lankoder]
      }
    }

    kommun_df <- purrr::map_dfr(slugs, function(slug) {
      url <- paste0(KONSUMTIONSKOMPASSEN_URL, "/", slug)
      redan_cachad <- !is.null(.konsumtionskompassen_cache[[url]])
      sida <- konsumtionskompassen_sida_cachad(url)
      if (!redan_cachad) Sys.sleep(0.2)  # artig paus, bara vid nya hämtningar
      konsumtionskompassen_kommun_ar(sida)
    }, .progress = if (visa_framsteg) "Hämtar länssidor" else FALSE)
  }

  resultat <- dplyr::bind_rows(sverige_df, lan_df, kommun_df)

  if (!identical(niva, "alla")) {
    resultat <- resultat[resultat$niva == niva, ]
  }

  if (!identical(region, "*")) {
    resultat <- resultat[resultat$regionkod %in% region |
                           tolower(resultat$region_namn) %in% tolower(region), ]
  }

  if (!identical(ar, "*")) {
    onskade_ar <- if (identical(ar, "9999")) {
      max(resultat$ar, na.rm = TRUE)  # "9999" = senaste tillgängliga år
    } else {
      as.integer(ar)
    }
    resultat <- resultat[resultat$ar %in% onskade_ar, ]
  }

  dplyr::arrange(resultat, dplyr::across(c("niva", "region_namn", "ar")))
}


#' Befolkningsviktat utsläpp för en egen kommungrupp
#'
#' Beräknar ett befolkningsviktat medelvärde av `kg_co2e_per_capita` per år
#' för ett godtyckligt urval kommuner (t.ex. en funktionell region eller en
#' jämförelsegrupp). För ett officiellt läns- eller riksvärde ska i stället
#' raden för länet eller riket i [hamta_konsumtionskompassen_data()] användas,
#' eftersom det är SEI:s eget värde och inte en rekonstruktion.
#'
#' @param kommun_df Resultat från [hamta_konsumtionskompassen_data()] med
#'   `niva = "kommun"` eller `"alla"` (kolumnerna `niva`, `ar`, `befolkning`
#'   och `kg_co2e_per_capita` krävs).
#'
#' @return En `tibble` med `ar`, `kg_co2e_per_capita` (viktat) och
#'   `befolkning_total`.
#' @export
konsumtionskompassen_viktat_regionvarde <- function(kommun_df) {
  kommun_df <- kommun_df[kommun_df$niva == "kommun", ]
  kommun_df |>
    dplyr::group_by(dplyr::across("ar")) |>
    dplyr::summarise(
      kg_co2e_per_capita = stats::weighted.mean(.data[["kg_co2e_per_capita"]], w = .data[["befolkning"]]),
      befolkning_total = sum(.data[["befolkning"]]),
      .groups = "drop"
    )
}
