# Delad byggsats för "utforska"-gadgetar (RStudio-addins som söker bland ett pakets funktioner och
# bygger ett parameterformulär generiskt utifrån formals()) - först byggd för
# rddiagramkatalog::diagramkatalog_utforska(), nu generaliserad hit så att andra paket (t.ex.
# rdhamtadata) kan göra samma sak utan att duplicera koden. Varje paket bygger fortfarande sin egen
# gadget (UI, förhandsvisning, "skriv till fil") - det som delas är sökindexet, hjälptextvisningen
# och parameterformuläret (listrutor för match.arg/region/SCB-värden, annars text/kryssruta).
#
# Alla funktioner tar `paket` (paketnamnet som text) som första argument, i stället för att vara
# hårdkodade mot ett visst paket.

.rdverktyg_utforska_cache <- new.env(parent = emptyenv())

#' @noRd
intern_utforska_rd_text <- function(rd, tag) {
  idx <- which(tools:::RdTags(rd) == tag)
  if (length(idx) == 0) return(NA_character_)
  trimws(paste(unlist(rd[idx]), collapse = " "))
}

# tools::Rd_db() läser paketets ihoppackade lazy-load-hjälpdatabas (help/<paket>.rdb) - en resurs
# som kan bli tillfälligt låst eller skadad oberoende av koden här (t.ex. av OneDrive-synk eller ett
# antivirusprogram som håller filen låst mitt i en installation på Windows). Ger ett begripligt,
# handlingsbart felmeddelande i stället för R:s kryptiska "lazy-load database is corrupt"/"internal
# error in R_decompress1".
#' @noRd
intern_utforska_rd_db <- function(paket) {
  tryCatch(
    tools::Rd_db(paket),
    error = function(e) {
      stop(
        "Kunde inte läsa ", paket, "s hjälpdatabas (", conditionMessage(e), ").\n",
        "Prova först att starta om R/RStudio och försök igen - det brukar bero på en\n",
        "tillfällig låsning av hjälpfilerna. Om felet består, installera om paketet:\n",
        "  remove.packages(\"", paket, "\")\n",
        "  rdverktyg::rdpaket_uppdatera_alla(installera_saknade_paket = TRUE)",
        call. = FALSE
      )
    }
  )
}

#' Renderar en funktions fullständiga hjälptext (`?funktionsnamn`) till text
#'
#' Används av `*_utforska()`-gadgetar (se t.ex. `rddiagramkatalog::diagramkatalog_utforska()`) för
#' att visa hjälptexten i en egen ruta i stället för RStudios Hjälp-ruta, som annars kan hamna bakom
#' gadgetens eget dialogfönster.
#'
#' @param paket Paketnamnet (text), t.ex. `"rddiagramkatalog"`.
#' @param fn Funktionsnamnet (text).
#' @return Hjälptexten som en sträng (`underline_titles = FALSE` undviker `Rd2txt()`s annars
#'   inkluderade "_T_e_c_k_e_n backspace"-understrykning, som bara är tänkt för en riktig terminal).
#' @export
utforska_funktion_hjalptext <- function(paket, fn) {
  rd_db <- intern_utforska_rd_db(paket)
  rd <- rd_db[[paste0(fn, ".Rd")]]
  if (is.null(rd)) return(paste("Ingen hjälptext hittades för", fn, "."))

  con <- textConnection("buffer", "w", local = TRUE)
  tools::Rd2txt(rd, out = con, options = list(underline_titles = FALSE))
  close(con)
  paste(buffer, collapse = "\n")
}

#' Samma hjälptext som [utforska_funktion_hjalptext()], men som HTML
#'
#' Rubrikraderna ("Description:", "Arguments:", "Usage:" osv. - de rader `Rd2txt()` skriver utan
#' inledande blanksteg och med ett avslutande kolon) får `<strong>`-taggar. Övriga rader HTML-eskapas.
#' Används när hjälptexten visas i en `shiny::modalDialog()` via `shiny::HTML()`.
#'
#' @inheritParams utforska_funktion_hjalptext
#' @return Hjälptexten som en HTML-sträng.
#' @export
utforska_funktion_hjalptext_html <- function(paket, fn) {
  text <- utforska_funktion_hjalptext(paket, fn)
  rader <- strsplit(text, "\n", fixed = TRUE)[[1]]
  rader <- gsub("&", "&amp;", rader, fixed = TRUE)
  rader <- gsub("<", "&lt;", rader, fixed = TRUE)
  rader <- gsub(">", "&gt;", rader, fixed = TRUE)
  ar_rubrik <- grepl("^[A-Za-zÅÄÖåäö][A-Za-zÅÄÖåäö ]*:$", rader)
  rader[ar_rubrik] <- paste0("<strong>", rader[ar_rubrik], "</strong>")
  paste(rader, collapse = "\n")
}

#' Bygg sökindex för ett pakets funktioner (för en `sok_*()`/`*_utforska()`-gadget)
#'
#' En rad per exporterad funktion som matchar `funktionsfilter`, med titel, beskrivning och
#' parameterdokumentation (allt från `.Rd`-filen, dvs. samma text som `?funktionsnamn` visar)
#' hopslaget till en sökbar textsträng.
#'
#' @param paket Paketnamnet (text).
#' @param funktionsfilter Reguljärt uttryck mot paketets exporterade funktionsnamn, t.ex.
#'   `"^(diag_|karta_gg_|karta_lf_)"` eller `"^hamta_"`. Används för att välja ut funktionerna att
#'   söka bland - t.ex. inte paketets egna katalogverktyg.
#' @return En `data.frame` med `funktion`, `titel` och `sokbar_text`.
#' @export
utforska_index <- function(paket, funktionsfilter) {
  rd_db <- intern_utforska_rd_db(paket)
  funktioner <- sort(grep(funktionsfilter, getNamespaceExports(paket), value = TRUE))

  rader <- lapply(funktioner, function(fn) {
    rd <- rd_db[[paste0(fn, ".Rd")]]
    if (is.null(rd)) {
      return(data.frame(funktion = fn, titel = NA_character_,
                         sokbar_text = fn, stringsAsFactors = FALSE))
    }

    titel <- intern_utforska_rd_text(rd, "\\title")
    beskrivning <- intern_utforska_rd_text(rd, "\\description")
    arg_text <- intern_utforska_rd_text(rd, "\\arguments")

    data.frame(
      funktion = fn,
      titel = titel,
      sokbar_text = paste(fn, titel, beskrivning, arg_text, sep = " "),
      stringsAsFactors = FALSE
    )
  })

  do.call(rbind, rader)
}

#' Cachad variant av [utforska_index()]
#'
#' Bygger om sökindexet bara om man explicit ber om det (t.ex. efter att fler funktioner lagts till
#' och paketet laddats om i samma session) - annars återanvänds den cachade versionen från förra
#' anropet. En egen cache hålls per `paket`.
#'
#' @inheritParams utforska_index
#' @param forcera_omladdning `TRUE` bygger om indexet från paketets `.Rd`-filer.
#' @export
utforska_index_cached <- function(paket, funktionsfilter, forcera_omladdning = FALSE) {
  nyckel <- paste0("index_", paket)
  if (forcera_omladdning || is.null(.rdverktyg_utforska_cache[[nyckel]])) {
    .rdverktyg_utforska_cache[[nyckel]] <- utforska_index(paket, funktionsfilter)
  }
  .rdverktyg_utforska_cache[[nyckel]]
}

# Kopierar en eller flera funktionsnamn (en per rad) till urklippshanteraren. Misslyckas tyst
# (returnerar FALSE) om paketet clipr inte är installerat eller om ingen urklippshanterare finns
# tillgänglig (t.ex. en headless Linux-miljö utan xclip/xsel) - urklippskopiering är bara en
# bekvämlighet och ska aldrig få ett sok_*()-anrop att krascha.
#' Kopiera genererad kod till urklipp, i en `*_utforska()`-gadget
#'
#' Används av en gadgets "Kopiera kod"-knapp. Försöker i tur och ordning: urklipp (`clipr`), infoga i
#' det aktiva RStudio-skriptet (`rstudioapi`, om urklipp inte går att nå), och som sista utväg skriva
#' ut koden i konsolen. Visar alltid en `shiny::showNotification()` som beskriver vad som hände, så
#' anroparen (gadgetens `observeEvent()`) inte behöver upprepa den logiken.
#'
#' @param kod Koden (text) att kopiera.
#' @return Osynligt `kod`.
#' @export
utforska_kopiera_kod <- function(kod) {
  kopierad <- requireNamespace("clipr", quietly = TRUE) && clipr::clipr_available() &&
    !inherits(try(clipr::write_clip(kod, allow_non_interactive = TRUE), silent = TRUE), "try-error")
  if (kopierad) {
    shiny::showNotification("Koden är kopierad till urklipp.", type = "message", duration = 4)
  } else if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
    rstudioapi::insertText(kod)
    shiny::showNotification("Urklippet gick inte att nå - koden har infogats i skriptet.", type = "warning", duration = 7)
  } else {
    message(kod)
    shiny::showNotification("Urklippet gick inte att nå - koden har skrivits ut i konsolen.", type = "warning", duration = 7)
  }
  invisible(kod)
}

#' Kopiera funktionsnamn till urklipp, om möjligt
#'
#' Används av `sok_*()`-funktioner (t.ex. `rddiagramkatalog::sok_diagram()`) för att lägga matchande
#' funktionsnamn i urklippshanteraren. Misslyckas tyst (returnerar `FALSE`) om `clipr` saknas eller
#' ingen urklippshanterare är tillgänglig.
#'
#' @param funktionsnamn En eller flera funktionsnamn.
#' @return Osynligt `TRUE`/`FALSE`.
#' @export
utforska_kopiera_till_urklipp <- function(funktionsnamn) {
  if (!requireNamespace("clipr", quietly = TRUE) || !clipr::clipr_available()) {
    return(invisible(FALSE))
  }
  tryCatch({
    clipr::write_clip(paste(funktionsnamn, collapse = "\n"))
    invisible(TRUE)
  }, error = function(e) invisible(FALSE))
}

# ---- Parameterformulär: listrutor (valbara värden) ----
#
# Tre källor, i den här ordningen, för varje parameter:
#   1. `match.arg()`-parametrar: valen står i standardvärdet (c("a", "b", ...)), enkelval.
#   2. Regionparametrar (`region_vekt`, `jmfr_region`): sökbar lista med riket, län och kommuner
#      från hamtaregtab(), där namnet visas och koden skickas.
#   3. SCB-parametrar: koden läses ur funktionen. Används en parameter direkt i `query = list(...)`
#      i ett anrop till pxweb2r::pxweb2_get_data(table = "TABxxxx", ...) hör den till den tabellen
#      och variabeln, och de giltiga värdena slås upp med pxweb2r::pxweb2_get_values() när
#      funktionen väljs (cachas under sessionen). Kopplingen godkänns bara om parameterns
#      standardvärde finns bland variabelns klartexter eller koder, så en parameter som bara råkar
#      användas i en `if`-sats (t.ex. en boolesk parameter) aldrig får en listruta.
# Allt som inte hittas får den vanliga textrutan, så inget slutar fungera.

# standardvärdet för en parameter som R-värde (NULL om det inte går att utvärdera)
#' @noRd
intern_utforska_standardvarde <- function(paket, fn, namn) {
  utrymme <- asNamespace(paket)
  uttryck <- formals(get(fn, envir = utrymme))[[namn]]
  if (missing(uttryck) || identical(uttryck, quote(expr = ))) return(NULL)
  tryCatch(eval(uttryck, envir = utrymme), error = function(e) NULL)
}

# parametrar som valideras med match.arg() i funktionen
#' @noRd
intern_utforska_matcharg <- function(paket, fn) {
  kropp <- paste(deparse(body(get(fn, envir = asNamespace(paket)))), collapse = " ")
  namn <- setdiff(names(formals(get(fn, envir = asNamespace(paket)))), "...")
  namn[vapply(namn, function(n) grepl(paste0("match.arg\\(", n, "[,)]"), kropp), logical(1))]
}

# koppling parameter -> (tabell, variabel) ur pxweb2_get_data-anrop i funktionens kod. Följer enkla
# tilldelningar (`tid_vekt <- tid_koder[...]` och sedan `Tid = tid_vekt`) upp till tre led, så att
# parametrar som bearbetas lite innan de skickas också hittas. Felaktiga kopplingar sorteras bort
# senare, när standardvärdet jämförs med SCB:s värden.
#' @noRd
intern_utforska_pxweb_koppling <- function(paket, fn) {
  fun <- get(fn, envir = asNamespace(paket))
  params <- setdiff(names(formals(fun)), "...")

  # första passet: alla tilldelningar (variabel -> variabler i högerledet)
  tilldelningar <- list()
  samla <- function(e) {
    if (missing(e) || !is.call(e)) return(invisible())
    if (is.symbol(e[[1]]) && as.character(e[[1]]) %in% c("<-", "=") && length(e) == 3 && is.symbol(e[[2]])) {
      namn <- as.character(e[[2]])
      tilldelningar[[namn]] <<- unique(c(tilldelningar[[namn]], all.vars(e[[3]])))
    }
    for (i in seq_along(e)) {
      el <- e[[i]]
      if (!missing(el)) samla(el)
    }
  }
  samla(body(fun))

  # parametrar som ett uttryck i slutänden bygger på
  till_parametrar <- function(symboler, djup = 3) {
    ut <- intersect(symboler, params)
    if (djup > 0) {
      for (sym in setdiff(symboler, params)) {
        if (!is.null(tilldelningar[[sym]])) ut <- c(ut, till_parametrar(tilldelningar[[sym]], djup - 1))
      }
    }
    unique(ut)
  }

  rader <- list()
  gå <- function(e) {
    if (missing(e) || !is.call(e)) return(invisible())
    fnamn <- tryCatch(paste(deparse(e[[1]]), collapse = ""), error = function(x) "")
    if (grepl("pxweb2_get_data$", fnamn)) {
      a <- as.list(e)[-1]
      nm <- names(a); if (is.null(nm)) nm <- rep("", length(a))
      tabell <- if ("table" %in% nm) a[["table"]] else a[[which(nm == "")[1]]]
      q <- a[["query"]]
      if (is.character(tabell) && length(tabell) == 1 && is.call(q) && identical(deparse(q[[1]]), "list")) {
        qa <- as.list(q)[-1]
        for (i in seq_along(qa)) {
          for (p in till_parametrar(all.vars(qa[[i]]))) {
            rader[[length(rader) + 1]] <<- data.frame(param = p, tabell = tabell, variabel = names(qa)[i])
          }
        }
      }
    }
    for (i in seq_along(e)) {
      el <- e[[i]]
      if (!missing(el)) gå(el)
    }
  }
  gå(body(fun))
  if (length(rader) == 0) return(data.frame(param = character(), tabell = character(), variabel = character()))
  koppling <- do.call(rbind, rader)
  # första träffen per parameter och variabel; parametrar som kopplas till flera olika variabler är för osäkra
  koppling <- koppling[!duplicated(koppling[c("param", "variabel")]), ]
  koppling[!(duplicated(koppling$param) | duplicated(koppling$param, fromLast = TRUE)), ]
}

# SCB-värden (kod och klartext) för en variabel i en tabell, cachade under sessionen. Oberoende av
# paket - SCB:s tabell-id:n är globalt unika.
#' @noRd
intern_utforska_scb_varden <- function(tabell, variabel) {
  nyckel <- paste("varden", tabell, variabel)
  if (is.null(.rdverktyg_utforska_cache[[nyckel]])) {
    .rdverktyg_utforska_cache[[nyckel]] <- tryCatch(
      as.data.frame(pxweb2r::pxweb2_get_values(tabell, variabel, quiet = TRUE))[, c("code", "label")],
      error = function(e) NA)
  }
  v <- .rdverktyg_utforska_cache[[nyckel]]
  if (is.data.frame(v)) v else NULL
}

# regionlistan (riket, län, kommuner)
#' @noRd
intern_utforska_regioner <- function() {
  tryCatch(as.data.frame(hamtaregtab()), error = function(e) NULL)
}

# Specifikation för en listruta: choices (värde = det som skickas, namn = det som visas), selected, multiple.
#' @noRd
intern_utforska_spec <- function(choices, standard, multiple) {
  valda <- standard[!is.na(standard)]
  # valda värden som saknas bland valen läggs till, så att standardvärdet alltid syns och kan skickas
  saknas <- setdiff(as.character(valda), unname(choices))
  choices <- c(choices, stats::setNames(saknas, saknas))
  list(choices = choices, selected = as.character(valda), multiple = multiple, numeriskt = is.numeric(standard))
}

#' Alla listrutor för en funktion i ett parameterformulär
#'
#' Bygger, för varje parameter i `fn`, en specifikation för en listruta om parametern är en
#' `match.arg()`-parameter, en region (`region_vekt`/`jmfr_region`) eller kopplad till ett
#' `pxweb2r::pxweb2_get_data()`-anrop i funktionens kod - annars saknas parametern i resultatet (och
#' ritas som en vanlig text-/kryssruta av [utforska_inputfalt()]).
#'
#' @inheritParams utforska_funktion_hjalptext
#' @return En namngiven lista (parameternamn -> spec). Parametrar utan listruta saknas i listan.
#' @export
utforska_listrutor <- function(paket, fn) {
  namn <- setdiff(names(formals(get(fn, envir = asNamespace(paket)))), "...")
  spec <- list()

  # 1. match.arg
  for (p in intern_utforska_matcharg(paket, fn)) {
    standard <- intern_utforska_standardvarde(paket, fn, p)
    if (is.character(standard) && length(standard) > 1) {
      spec[[p]] <- intern_utforska_spec(stats::setNames(standard, standard), standard[1], multiple = FALSE)
    }
  }

  # 2. regioner
  regionparametrar <- intersect(c("region_vekt", "jmfr_region"), namn)
  if (length(regionparametrar) > 0) {
    regtab <- intern_utforska_regioner()
    if (!is.null(regtab) && nrow(regtab) > 0) {
      val <- stats::setNames(regtab$regionkod, paste0(regtab$region, " (", regtab$regionkod, ")"))
      for (p in regionparametrar) {
        standard <- intern_utforska_standardvarde(paket, fn, p)
        if (is.character(standard)) spec[[p]] <- intern_utforska_spec(val, standard, multiple = identical(p, "region_vekt"))
      }
    }
  }

  # 3. SCB-parametrar
  koppling <- intern_utforska_pxweb_koppling(paket, fn)
  koppling <- koppling[!koppling$param %in% names(spec) & !koppling$param %in% c("region_vekt", "jmfr_region"), ]
  for (i in seq_len(nrow(koppling))) {
    p <- koppling$param[i]
    standard <- intern_utforska_standardvarde(paket, fn, p)
    if (is.logical(standard) && !all(is.na(standard))) next          # booleska parametrar får kryssrutor
    if (is.function(standard) || is.list(standard)) next
    varden <- intern_utforska_scb_varden(koppling$tabell[i], koppling$variabel[i])
    if (is.null(varden)) next
    varden <- varden[!duplicated(varden$label), ]
    s <- standard[!is.na(standard)]

    if (identical(koppling$variabel[i], "Tid")) {
      koder <- varden$code[order(varden$code, decreasing = TRUE)]
      choices <- c("senaste år" = "9999", "alla år" = "*", stats::setNames(koder, koder))
      spec[[p]] <- intern_utforska_spec(choices, standard, multiple = TRUE)
      next
    }

    if (length(s) > 0) {
      s_text <- as.character(s)
      if (all(s_text %in% varden$label)) {
        choices <- stats::setNames(varden$label, varden$label)
      } else if (all(s_text %in% varden$code)) {
        choices <- stats::setNames(varden$code, paste0(varden$label, " (", varden$code, ")"))
      } else {
        next                      # standardvärdet finns inte bland variabelns värden - troligen fel koppling
      }
    } else if (grepl("klartext", p)) {
      choices <- stats::setNames(varden$label, varden$label)
    } else if (grepl("koder?$|_vekt$", p)) {
      choices <- stats::setNames(varden$code, paste0(varden$label, " (", varden$code, ")"))
    } else {
      next
    }
    spec[[p]] <- intern_utforska_spec(choices, standard, multiple = length(s) != 1)
  }
  spec
}

#' Inmatningsfält för en parameter i ett parameterformulär
#'
#' Listruta om det finns en spec (från [utforska_listrutor()]), annars kryssruta (booleskt
#' standardvärde) eller textruta.
#'
#' @param namn Parameterns namn.
#' @param standard Parameterns standardvärde (R-värde, från `formals()`).
#' @param spec Specifikationen från [utforska_listrutor()] för just denna parameter, eller `NULL`.
#' @return En shiny-tagg (`shiny::selectizeInput()`, `shiny::checkboxInput()` eller `shiny::textInput()`).
#' @export
utforska_inputfalt <- function(namn, standard, spec = NULL) {
  input_id <- paste0("param_", namn)
  if (!is.null(spec)) {
    return(shiny::selectizeInput(
      input_id, namn, choices = spec$choices, selected = spec$selected, multiple = spec$multiple,
      options = list(create = TRUE, placeholder = "standard, eller skriv ett eget värde")))
  }
  if (identical(standard, TRUE) || identical(standard, FALSE)) {
    return(shiny::checkboxInput(input_id, namn, value = isTRUE(standard)))
  }
  shiny::textInput(input_id, namn, value = paste(deparse(standard), collapse = " "))
}

#' R-koden för en parameters värde i ett genererat funktionsanrop
#'
#' @param standard Parameterns standardvärde (R-värde).
#' @param varde Fältets aktuella värde (från `input[[...]]`).
#' @param spec Listrutans specifikation (`NULL` för text- och kryssrutor, som skickas som vanligt).
#' @return En textsträng med R-kod för parameterns värde.
#' @export
utforska_kodtext <- function(standard, varde, spec = NULL) {
  if (is.null(varde)) return(paste(deparse(standard), collapse = " "))
  if (is.null(spec)) {
    if (identical(standard, TRUE) || identical(standard, FALSE)) return(if (isTRUE(varde)) "TRUE" else "FALSE")
    return(as.character(varde))
  }
  varde <- varde[nzchar(varde)]
  if (length(varde) == 0) return(paste(deparse(standard), collapse = " "))    # tom listruta = standardvärdet
  if (isTRUE(spec$numeriskt) && !anyNA(suppressWarnings(as.numeric(varde)))) varde <- as.numeric(varde)
  paste(deparse(varde), collapse = " ")
}
