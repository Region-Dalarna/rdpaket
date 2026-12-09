# Funktioner för att skicka notiser till Microsoft Teams via webhooks i
# Microsoft Workflows. En webhook-url skapas i Workflows och kan trigga olika
# åtgärder (meddelande i en Teams-kanal, mejl m.m.). Urlerna sparas i keyring
# (Windows autentiseringshanterare) med service "ms_workflow" och ett
# användarnamn som anger typen, t.ex. "produktion", "test" eller "personlig".
# Vill man testa i produktionskanalen kan samma url läggas under båda.
#
# Inga urler får förekomma i kod, exempel, tester eller dokumentation, och de
# skrivs aldrig ut i meddelanden. Funktionerna som skickar något kastar aldrig
# fel: en misslyckad notis får inte stoppa en schemalagd körning.

#' Hämta en Teams-webhook-url ur keyring
#'
#' Hämtar url:en för en webhook (typ, t.ex. `"produktion"` eller `"test"`) som
#' sparats i keyring med [teams_spara_url()]. Saknas paketet `keyring`, stöd
#' för keyring i miljön, eller posten, ges ett meddelande och `NULL`.
#'
#' @param typ Typ av webhook, anges som användarnamn i keyring.
#' @param service Tjänstnamn i keyring (standard `"ms_workflow"`).
#'
#' @return Url:en som en textsträng, eller `NULL` om den inte kunde hämtas.
#' @seealso [teams_spara_url()], [teams_skicka()]
#' @examples
#' \dontrun{
#' if (!is.null(teams_hamta_url("test"))) message("test-url finns")
#' }
#' @export
teams_hamta_url <- function(typ, service = "ms_workflow") {
  if (!requireNamespace("keyring", quietly = TRUE)) {
    message("\u274c Paketet 'keyring' \u00e4r inte installerat.")
    return(NULL)
  }

  stods <- tryCatch(keyring::has_keyring_support(), error = function(e) FALSE)
  if (!stods) {
    message("\u274c Keyring st\u00f6ds inte i denna milj\u00f6 (has_keyring_support() == FALSE).")
    return(NULL)
  }

  # Kan misslyckas om Credential Manager inte är åtkomlig i Aktivitetsschemaläggarens kontext
  poster <- tryCatch(
    keyring::key_list(service = service),
    error = function(e) {
      message("\u274c Kunde inte l\u00e4sa keyring (key_list): ", conditionMessage(e))
      NULL
    }
  )
  if (is.null(poster)) return(NULL)

  if (!typ %in% poster$username) {
    message("\u2139\ufe0f  Hittade ingen post f\u00f6r service '", service, "' med anv\u00e4ndare '", typ, "'.")
    return(NULL)
  }

  url <- tryCatch(
    keyring::key_get(service, username = typ),
    error = function(e) {
      message("\u274c Kunde inte h\u00e4mta url fr\u00e5n keyring (key_get): ", conditionMessage(e))
      NULL
    }
  )
  if (is.null(url) || !nzchar(url)) return(NULL)
  url
}

#' Spara en Teams-webhook-url i keyring
#'
#' Ett tunt skal runt `keyring::key_set_with_value()`. Körs en gång per maskin
#' och användare. Url:en skrivs inte ut.
#'
#' @param typ Typ av webhook (`"produktion"`, `"test"`, `"personlig"` ...),
#'   sparas som användarnamn i keyring.
#' @param url Webhook-url från Microsoft Workflows.
#' @param service Tjänstnamn i keyring (standard `"ms_workflow"`).
#'
#' @return `TRUE`, osynligt.
#' @seealso [teams_hamta_url()]
#' @examples
#' \dontrun{
#' teams_spara_url("test", url = "<url från Workflows>")
#' }
#' @export
teams_spara_url <- function(typ, url, service = "ms_workflow") {
  if (!requireNamespace("keyring", quietly = TRUE)) {
    stop("Paketet 'keyring' beh\u00f6vs f\u00f6r att spara url:en.", call. = FALSE)
  }
  if (!is.character(url) || length(url) != 1 || !nzchar(url)) {
    stop("`url` m\u00e5ste vara en textstr\u00e4ng.", call. = FALSE)
  }
  keyring::key_set_with_value(service = service, username = typ, password = url)
  invisible(TRUE)
}

# --- Bygg payload (rena funktioner, ingen nätverkstrafik) -------------------

# Omsluter en adaptive card-body i det meddelande Workflows tar emot. `extra`
# är fält som läggs mellan `type` och `attachments` (används av rapporten).
teams_bygg_meddelande <- function(body, extra = list()) {
  c(
    list(type = "message"),
    extra,
    list(
      attachments = list(
        list(
          contentType = "application/vnd.microsoft.card.adaptive",
          content = list(
            `$schema` = "http://adaptivecards.io/schemas/adaptive-card.json",
            type = "AdaptiveCard",
            version = "1.4",
            body = body
          )
        )
      )
    )
  )
}

# Payload för teams_skicka(): ett enda TextBlock.
teams_bygg_text <- function(meddelande) {
  teams_bygg_meddelande(list(list(type = "TextBlock", text = meddelande, wrap = TRUE)))
}

# Payload för teams_skicka_kort(): en rubrik följd av ett TextBlock per rad.
teams_bygg_kort <- function(rubrik, rader = character(0), lyckad = TRUE) {
  rubrik_block <- list(
    type = "TextBlock", text = rubrik, weight = "Bolder", size = "Medium",
    color = if (lyckad) "Good" else "Attention", wrap = TRUE
  )
  rad_block <- purrr::map(rader, ~ list(type = "TextBlock", text = .x, wrap = TRUE, spacing = "Small"))
  teams_bygg_meddelande(c(list(rubrik_block), unname(rad_block)))
}

# Payload för teams_skicka_rapport(). Fälten (type, antal_fel, alla_fel,
# status_rapport, loggfil_lank, attachments) och kortets innehåll är
# oförändrade jämfört med den tidigare funktionen skicka_teams_rapport(),
# eftersom Workflows-flödet för produktion använder de extra fälten.
teams_bygg_rapport_payload <- function(typ, sammanfattning, start_tid, slut_tid,
                                       status_rapport, loggfil) {
  alla_fel    <- sammanfattning$alla_fel
  alla_ok     <- sammanfattning$alla_ok
  antal_fel   <- sammanfattning$antal_fel
  antal_ok    <- sammanfattning$antal_ok
  antal_filer <- sammanfattning$antal_filer
  korda_grupper <- sammanfattning$korda_grupper

  total_tid <- round(as.numeric(difftime(slut_tid, start_tid, units = "mins")), 1)

  loggfil_lank_html <- paste0('<b>F\u00f6r att se hela loggfilen, klicka h\u00e4r: </b><a href="file:///', loggfil,
                              '">Loggfil med samtliga statusrapporter</a>')

  status_rapport <- gsub("\n", "<br>", status_rapport)

  alla_fel_html <- if (length(alla_fel) == 0) {
    "Inga fel rapporterade"
  } else {
    paste(
      purrr::map_chr(alla_fel, ~ paste0("❌ [", .x$korningsmapp, "] ", .x$filnamn, " – ", .x$felmeddelande)),
      collapse = "<br>"
    )
  }

  card_color <- if (antal_fel == 0) "good" else "attention"

  header_text <- "✔ Schemalagd körning klar"

  grupper_text <- paste0("📂 **Körda skriptgrupper:**\n",
                         paste0("- ", korda_grupper, collapse = "\n"))

  tider_text <- paste0(
    "🕒 **Start:** ", format(start_tid, "%Y-%m-%d %H:%M:%S"), "\n",
    "🕒 **Slut:** ",  format(slut_tid, "%Y-%m-%d %H:%M:%S"), "\n",
    "⏱ **Total tid:** ", total_tid, " min"
  )

  status_text <- paste0(
    "📊 **Skriptkörning:**\n",
    "- Totalt: ", antal_filer, "\n",
    "- OK: ", antal_ok, "\n",
    "- Fel: ", antal_fel
  )

  fel_text <- if (antal_fel > 0) {
    paste0("❌ **Följande skript misslyckades:**\n",
           paste(purrr::map_chr(alla_fel, ~ paste0("- [", .x$korningsmapp, "] ", .x$filnamn, ": ", .x$felmeddelande)),
                 collapse = "\n"))
  } else {
    "✅ Alla skript kördes utan fel."
  }

  # Lyckade skript listas bara för typen "test"
  ok_text <- if (antal_ok > 0 && tolower(typ) == "test") {
    paste0("✅ **Följande skript har körts utan fel:**\n",
           paste(purrr::map_chr(alla_ok, ~ paste0("- [", .x$korningsmapp, "] ", .x$filnamn, " (", .x$kortid_sek, " sek)")),
                 collapse = "\n"))
  } else {
    ""
  }

  card_body <- list(
    list(
      type  = "Container",
      style = card_color,       # "good" (grön) eller "attention" (röd)
      items = list(
        list(type = "TextBlock", text = header_text, weight = "Bolder", size = "Medium", wrap = TRUE),
        list(type = "TextBlock", text = grupper_text, wrap = TRUE, spacing = "Medium"),
        list(type = "TextBlock", text = tider_text, wrap = TRUE, spacing = "Medium"),
        list(type = "TextBlock", text = status_text, wrap = TRUE, spacing = "Medium"),
        list(type = "TextBlock", text = fel_text, wrap = TRUE, spacing = "Medium"),
        list(type = "TextBlock", text = ok_text, wrap = TRUE, spacing = "Medium")
      )
    ),
    list(
      type = "TextBlock",
      text = "📁 Mer information finns i loggfilen:",
      wrap = TRUE
    ),
    list(
      type = "TextBlock",
      text = paste0("*", loggfil, "*"),
      wrap = TRUE,
      spacing = "None",
      fontType = "Monospace",
      size = "Small",
      isSubtle = TRUE
    )
  )

  teams_bygg_meddelande(
    card_body,
    extra = list(
      antal_fel = antal_fel,             # antal fel i körningen
      alla_fel = alla_fel_html,          # vilka skript som fick fel (text om alla gick bra)
      status_rapport = status_rapport,   # lista på alla skript som körts
      loggfil_lank = loggfil_lank_html   # länk till loggfilen
    )
  )
}

# --- Skicka -----------------------------------------------------------------

# Själva HTTP-anropet, utbrutet så att det kan mockas i tester.
teams_http_post <- function(url, payload) {
  httr::POST(
    url = url,
    body = jsonlite::toJSON(payload, auto_unbox = TRUE),   # en JSON-sträng
    encode = "json",
    httr::add_headers(`Content-Type` = "application/json")
  )
}

# Skickar en payload till webhooken för `typ`. Kastar aldrig fel och skriver
# aldrig ut url:en (den döljs även i felmeddelanden från nätverksanropet).
# Returnerar svaret, eller NULL, osynligt.
teams_posta <- function(payload, typ) {
  url <- teams_hamta_url(typ)
  if (is.null(url)) {
    message("\u274c Ingen Teams-url hittades, meddelandet skickas inte.")
    return(invisible(NULL))
  }

  dolj_url <- function(text) gsub(url, "<url>", text, fixed = TRUE)

  res <- tryCatch(
    teams_http_post(url, payload),
    error = function(e) {
      message("\u274c Kunde inte skicka till Teams: ", dolj_url(conditionMessage(e)))
      NULL
    }
  )

  if (!is.null(res)) {
    fel <- tryCatch(httr::http_error(res), error = function(e) FALSE)
    if (isTRUE(fel)) {
      text <- tryCatch(httr::content(res, as = "text", encoding = "UTF-8"), error = function(e) "")
      message("\u274c Teams-webhook svarade ", httr::status_code(res), ": ", dolj_url(text))
    }
  }
  invisible(res)
}

#' Skicka ett enkelt meddelande till Teams
#'
#' Skickar en text som ett adaptivt kort via en webhook i Microsoft Workflows.
#' Funktionen kastar aldrig fel: saknas url eller misslyckas nätverksanropet
#' ges bara ett meddelande, så att en schemalagd körning inte stoppas.
#'
#' @param meddelande Texten som ska skickas.
#' @param typ Typ av webhook i keyring (se [teams_hamta_url()]). Standard
#'   `"test"`.
#'
#' @return Svaret från webhooken, eller `NULL` om inget skickades, osynligt.
#' @seealso [teams_skicka_kort()], [teams_skicka_rapport()], [teams_spara_url()]
#' @examples
#' \dontrun{
#' teams_skicka("Importen är klar", typ = "test")
#' }
#' @export
teams_skicka <- function(meddelande, typ = "test") {
  teams_posta(teams_bygg_text(meddelande), typ)
}

#' Skicka ett enkelt kort med rubrik och rader till Teams
#'
#' Skickar ett adaptivt kort med en fet rubrik (grön om `lyckad`, annars röd)
#' följd av ett textblock per element i `rader`. Funktionen kastar aldrig fel,
#' se [teams_skicka()].
#'
#' @param rubrik Kortets rubrik.
#' @param rader Teckenvektor med rader under rubriken.
#' @param lyckad `TRUE` ger grön rubrik, `FALSE` röd.
#' @param typ Typ av webhook i keyring (se [teams_hamta_url()]). Standard
#'   `"test"`.
#'
#' @return Svaret från webhooken, eller `NULL` om inget skickades, osynligt.
#' @examples
#' \dontrun{
#' teams_skicka_kort("Import klar", c("Rader: 1200", "Tid: 3 min"), lyckad = TRUE)
#' }
#' @export
teams_skicka_kort <- function(rubrik, rader = character(0), lyckad = TRUE, typ = "test") {
  teams_posta(teams_bygg_kort(rubrik, rader, lyckad), typ)
}

#' Skicka en rapport om schemalagda körningar till Teams
#'
#' Skickar ett adaptivt kort som sammanfattar en körning (körda grupper, tider,
#' antal ok/fel och eventuella fel) tillsammans med extra fält (`antal_fel`,
#' `alla_fel`, `status_rapport`, `loggfil_lank`) som Workflows-flödet kan
#' använda, t.ex. för att skicka mejl. Lyckade skript listas bara när
#' `typ == "test"`. Funktionen kastar aldrig fel, se [teams_skicka()].
#'
#' @param typ Typ av webhook i keyring (se [teams_hamta_url()]), `"test"` eller
#'   `"produktion"`.
#' @param sammanfattning Resultatet från [schema_sammanfatta()].
#' @param start_tid,slut_tid Start- och sluttid för körningen (`POSIXct`).
#'   Total tid (minuter, en decimal) räknas ut av funktionen.
#' @param status_rapport Text med en rad per skript, t.ex. loggrader från
#'   [schema_formatera_lograd()] ihopklistrade med radbrytning.
#' @param loggfil Sökväg till loggfilen, som länkas i rapporten.
#'
#' @return Svaret från webhooken, eller `NULL` om inget skickades, osynligt.
#' @seealso [schema_kor_grupp()], [schema_sammanfatta()]
#' @examples
#' \dontrun{
#' start_tid <- Sys.time()
#' resultat <- purrr::imap(korschema, ~ schema_kor_grupp(.y, .x, schema_mapp))
#' sammanfattning <- schema_sammanfatta(resultat)
#' status_rapport <- paste(
#'   c(purrr::map_chr(sammanfattning$alla_ok, schema_formatera_lograd, ok = TRUE),
#'     purrr::map_chr(sammanfattning$alla_fel, schema_formatera_lograd, ok = FALSE)),
#'   collapse = "\n"
#' )
#' if (!is.null(teams_hamta_url("produktion"))) {
#'   teams_skicka_rapport("produktion", sammanfattning, start_tid, Sys.time(),
#'                        status_rapport, loggfil = "g:/skript/loggfiler/logg.txt")
#' }
#' }
#' @export
teams_skicka_rapport <- function(typ = "test", sammanfattning, start_tid, slut_tid,
                                 status_rapport, loggfil) {
  payload <- tryCatch(
    teams_bygg_rapport_payload(typ, sammanfattning, start_tid, slut_tid, status_rapport, loggfil),
    error = function(e) {
      message("\u274c Kunde inte bygga Teams-rapporten: ", conditionMessage(e))
      NULL
    }
  )
  if (is.null(payload)) return(invisible(NULL))
  teams_posta(payload, typ)
}
