# Inga riktiga webhook-urler används: nätverksanropet och keyring mockas.
testa_url <- "https://webhook.invalid/hemlig-testurl"

sammanfattning_fel <- list(
  alla_fel = list(list(korningsmapp = "g1.txt", filnamn = "a.R", felmeddelande = "boom")),
  alla_ok = list(list(korningsmapp = "g1.txt", filnamn = "b.R", kortid_sek = 3)),
  korda_grupper = c("g1", "g2"),
  antal_ok = 1L, antal_fel = 1L, antal_filer = 2
)
sammanfattning_ok <- list(
  alla_fel = list(),
  alla_ok = list(list(korningsmapp = "g1.txt", filnamn = "b.R", kortid_sek = 3)),
  korda_grupper = "g1", antal_ok = 1L, antal_fel = 0L, antal_filer = 1
)
start <- as.POSIXct("2026-01-02 03:00:00", tz = "UTC")
slut  <- as.POSIXct("2026-01-02 03:12:34", tz = "UTC")

# Kopia av payloaden från den tidigare funktionen skicka_teams_rapport()
# (utan POST och keyring), med total_tid som parameter.
referens_payload <- function(typ, korda_grupper, antal_filer, alla_fel, alla_ok, antal_ok,
                             antal_fel, start_tid, slut_tid, total_tid, status_rapport, loggfil) {
  loggfil_lank <- loggfil
  loggfil_lank_html <- paste0('<b>För att se hela loggfilen, klicka här: </b><a href="file:///', loggfil_lank,
                              '">Loggfil med samtliga statusrapporter</a>')
  status_rapport <- gsub("\n", "<br>", status_rapport)
  alla_fel_html <- if (length(alla_fel) == 0) {
    "Inga fel rapporterade"
  } else {
    paste(vapply(alla_fel, function(.x) paste0("❌ [", .x$korningsmapp, "] ", .x$filnamn, " – ", .x$felmeddelande), ""),
          collapse = "<br>")
  }
  card_color <- if (antal_fel == 0) "good" else "attention"
  header_text <- "✔ Schemalagd körning klar"
  grupper_text <- paste0("📂 **Körda skriptgrupper:**\n", paste0("- ", korda_grupper, collapse = "\n"))
  tider_text <- paste0(
    "🕒 **Start:** ", format(start_tid, "%Y-%m-%d %H:%M:%S"), "\n",
    "🕒 **Slut:** ",  format(slut_tid, "%Y-%m-%d %H:%M:%S"), "\n",
    "⏱ **Total tid:** ", total_tid, " min"
  )
  status_text <- paste0("📊 **Skriptkörning:**\n", "- Totalt: ", antal_filer, "\n", "- OK: ", antal_ok, "\n", "- Fel: ", antal_fel)
  fel_text <- if (antal_fel > 0) {
    paste0("❌ **Följande skript misslyckades:**\n",
           paste(vapply(alla_fel, function(.x) paste0("- [", .x$korningsmapp, "] ", .x$filnamn, ": ", .x$felmeddelande), ""),
                 collapse = "\n"))
  } else "✅ Alla skript kördes utan fel."
  ok_text <- if (antal_ok > 0 & tolower(typ) == "test") {
    paste0("✅ **Följande skript har körts utan fel:**\n",
           paste(vapply(alla_ok, function(.x) paste0("- [", .x$korningsmapp, "] ", .x$filnamn, " (", .x$kortid_sek, " sek)"), ""),
                 collapse = "\n"))
  } else ""
  card_body <- list(
    list(type = "Container", style = card_color, items = list(
      list(type = "TextBlock", text = header_text, weight = "Bolder", size = "Medium", wrap = TRUE),
      list(type = "TextBlock", text = grupper_text, wrap = TRUE, spacing = "Medium"),
      list(type = "TextBlock", text = tider_text, wrap = TRUE, spacing = "Medium"),
      list(type = "TextBlock", text = status_text, wrap = TRUE, spacing = "Medium"),
      list(type = "TextBlock", text = fel_text, wrap = TRUE, spacing = "Medium"),
      list(type = "TextBlock", text = ok_text, wrap = TRUE, spacing = "Medium")
    )),
    list(type = "TextBlock", text = "📁 Mer information finns i loggfilen:", wrap = TRUE),
    list(type = "TextBlock", text = paste0("*", loggfil_lank, "*"), wrap = TRUE, spacing = "None",
         fontType = "Monospace", size = "Small", isSubtle = TRUE)
  )
  list(
    type = "message", antal_fel = antal_fel, alla_fel = alla_fel_html,
    status_rapport = status_rapport, loggfil_lank = loggfil_lank_html,
    attachments = list(list(
      contentType = "application/vnd.microsoft.card.adaptive",
      content = list(`$schema` = "http://adaptivecards.io/schemas/adaptive-card.json",
                     type = "AdaptiveCard", version = "1.4", body = card_body)
    ))
  )
}

test_that("rapportens payload är identisk med den tidigare funktionens", {
  for (typ in c("test", "produktion")) {
    for (s in list(sammanfattning_fel, sammanfattning_ok)) {
      ny <- teams_bygg_rapport_payload(typ, s, start, slut, "rad1\nrad2", "g:/loggar/logg.txt")
      ref <- referens_payload(typ, s$korda_grupper, s$antal_filer, s$alla_fel, s$alla_ok, s$antal_ok,
                              s$antal_fel, start, slut, 12.6, "rad1\nrad2", "g:/loggar/logg.txt")
      expect_identical(ny, ref)
      expect_identical(jsonlite::toJSON(ny, auto_unbox = TRUE), jsonlite::toJSON(ref, auto_unbox = TRUE))
    }
  }
})

test_that("rapportens payload har rätt fält och ok-lista bara för test", {
  p <- teams_bygg_rapport_payload("test", sammanfattning_fel, start, slut, "a\nb", "g:/logg.txt")
  expect_named(p, c("type", "antal_fel", "alla_fel", "status_rapport", "loggfil_lank", "attachments"))
  expect_equal(p$status_rapport, "a<br>b")
  expect_match(p$alla_fel, "boom")

  textblock <- function(p) vapply(p$attachments[[1]]$content$body[[1]]$items, function(i) i$text, "")
  expect_match(textblock(p)[6], "Följande skript har körts utan fel")
  prod <- teams_bygg_rapport_payload("produktion", sammanfattning_fel, start, slut, "a", "g:/logg.txt")
  expect_equal(textblock(prod)[6], "")
  expect_equal(teams_bygg_rapport_payload("test", sammanfattning_ok, start, slut, "a", "g:/logg.txt")$alla_fel,
               "Inga fel rapporterade")
})

test_that("teams_bygg_kort och teams_bygg_text bygger rätt struktur", {
  k <- teams_bygg_kort("Klart", c("rad 1", "rad 2"), lyckad = TRUE)
  expect_equal(k$type, "message")
  kort <- k$attachments[[1]]
  expect_equal(kort$contentType, "application/vnd.microsoft.card.adaptive")
  expect_equal(kort$content$type, "AdaptiveCard")
  expect_equal(kort$content$version, "1.4")
  expect_equal(kort$content$`$schema`, "http://adaptivecards.io/schemas/adaptive-card.json")
  body <- kort$content$body
  expect_length(body, 3)
  expect_equal(body[[1]], list(type = "TextBlock", text = "Klart", weight = "Bolder", size = "Medium",
                               color = "Good", wrap = TRUE))
  expect_equal(body[[2]], list(type = "TextBlock", text = "rad 1", wrap = TRUE, spacing = "Small"))

  expect_equal(teams_bygg_kort("Fel", lyckad = FALSE)$attachments[[1]]$content$body[[1]]$color, "Attention")
  expect_length(teams_bygg_kort("Bara rubrik")$attachments[[1]]$content$body, 1)

  t <- teams_bygg_text("hej")
  expect_equal(t$attachments[[1]]$content$body[[1]], list(type = "TextBlock", text = "hej", wrap = TRUE))
})

test_that("teams_skicka skickar payloaden till url:en för rätt typ", {
  skickat <- NULL
  local_mocked_bindings(
    teams_hamta_url = function(typ, ...) if (typ == "test") testa_url else NULL,
    teams_http_post = function(url, payload) {
      skickat <<- list(url = url, payload = payload)
      structure(list(status_code = 202L), class = "response")
    }
  )
  local_mocked_bindings(
    http_error = function(x, ...) FALSE,
    .package = "httr"
  )
  res <- teams_skicka("hej")
  expect_equal(skickat$url, testa_url)
  expect_equal(skickat$payload, teams_bygg_text("hej"))
  expect_false(is.null(res))

  skickat <- NULL
  expect_message(res <- teams_skicka("hej", typ = "saknas"), "Ingen Teams-url")
  expect_null(res)
  expect_null(skickat)
})

test_that("teams-funktionerna kastar aldrig fel och döljer url:en", {
  local_mocked_bindings(
    teams_hamta_url = function(typ, ...) testa_url,
    teams_http_post = function(url, payload) stop("Could not resolve host för ", url)
  )
  out <- capture.output(
    res <- teams_skicka("hej"),
    type = "message"
  )
  expect_null(res)
  expect_match(paste(out, collapse = "\n"), "Kunde inte skicka till Teams")
  expect_false(grepl("hemlig-testurl", paste(out, collapse = "\n"), fixed = TRUE))

  expect_no_error(suppressMessages(teams_skicka_kort("Rubrik", "rad")))
  expect_no_error(suppressMessages(
    teams_skicka_rapport("test", sammanfattning_ok, start, slut, "a", "g:/logg.txt")
  ))
  # trasig sammanfattning stoppar inte heller
  expect_no_error(suppressMessages(
    teams_skicka_rapport("test", list(), start, slut, "a", "g:/logg.txt")
  ))
})

test_that("teams_hamta_url returnerar NULL med meddelande när keyring saknar post", {
  skip_if_not_installed("keyring")
  local_mocked_bindings(
    has_keyring_support = function() TRUE,
    key_list = function(service) data.frame(service = service, username = "test"),
    .package = "keyring"
  )
  expect_message(res <- teams_hamta_url("produktion"), "Hittade ingen post")
  expect_null(res)
})

test_that("teams_hamta_url hämtar url:en ur keyring", {
  skip_if_not_installed("keyring")
  local_mocked_bindings(
    has_keyring_support = function() TRUE,
    key_list = function(service) data.frame(service = service, username = "test"),
    key_get = function(service, username) testa_url,
    .package = "keyring"
  )
  expect_equal(teams_hamta_url("test"), testa_url)
})

test_that("teams_spara_url validerar url:en", {
  skip_if_not_installed("keyring")
  expect_error(teams_spara_url("test", ""), "textsträng")
  expect_error(teams_spara_url("test", c("a", "b")), "textsträng")
})
