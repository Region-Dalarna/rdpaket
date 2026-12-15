# Syntetisk CSV i samma form som Statistikverktygets export: UTF-8 med BOM, rubrikrad, en summeringsrad
# "Totalt" och kommentarrader (#) sist.
skriv_varsel_csv <- function(rader = NULL) {
  fil <- withr::local_tempfile(fileext = ".csv", .local_envir = parent.frame())
  standard <- c(
    '2025,2025-12,01 - Stockholms län,"A - Jordbruk, skogsbruk och fiske",10',
    '2025,2025-12,01 - Stockholms län,"J - Informations- och kommunikationsverksamhet",100',
    '2025,2025-12,20 - Dalarnas län,"A - Jordbruk, skogsbruk och fiske",3',
    '2025,2025-12,20 - Dalarnas län,"J - Informations- och kommunikationsverksamhet",0',
    '2025,2025-12,99 - Ingen uppgift,"A - Jordbruk, skogsbruk och fiske",1',
    '2025,2025-12,99 - Ingen uppgift,"J - Informations- och kommunikationsverksamhet",2',
    '2026,2026-01,01 - Stockholms län,"K - Telekommunikation, dataprogrammering, datakonsultverksamhet, datainfrastruktur och annan informationsverksamhet",50',
    '2026,2026-01,20 - Dalarnas län,"K - Telekommunikation, dataprogrammering, datakonsultverksamhet, datainfrastruktur och annan informationsverksamhet",7',
    '2026,2026-01,20 - Dalarnas län,"O - Offentlig förvaltning och försvar;  obligatorisk socialförsäkring",4'
  )
  inneh <- c(
    "År,Period,Län,Näringsgren - avdelning,Antal personer",
    rader %||% standard,
    "Totalt,,,,177",
    "# Info,,,,",
    "# Skapad 2026-12-15T21:31:07.738Z,,,,"
  )
  # BOM + innehåll, utan avslutande radbrytning (som exporten)
  con <- file(fil, "wb")
  writeBin(c(as.raw(c(0xEF, 0xBB, 0xBF)), charToRaw(enc2utf8(paste(inneh, collapse = "\n")))), con)
  close(con)
  fil
}

test_that("varsel_af_lasa_csv läser BOM, tar bort Totalt och kommentarrader och tolkar kolumnerna", {
  df <- rdhamtadata:::varsel_af_lasa_csv(skriv_varsel_csv())
  expect_named(df, c("ar", "manad", "period", "regionkod", "region", "sni_version", "sni_kod", "bransch", "antal"))
  expect_equal(nrow(df), 9)
  expect_false(any(is.na(df$period)))
  expect_s3_class(df$manad, "Date")
  expect_equal(df$manad[1], as.Date("2025-12-01"))
  expect_type(df$antal, "integer")
  d <- df[df$regionkod == "20" & df$sni_kod == "A", ]
  expect_equal(d$region, "Dalarnas län")
  expect_equal(d$bransch, "Jordbruk, skogsbruk och fiske")
  expect_equal(d$antal, 3L)
  # dubbla blanksteg i etiketten rensas
  expect_true("Offentlig förvaltning och försvar; obligatorisk socialförsäkring" %in% df$bransch)
})

test_that("SNI 2025 börjar januari 2026", {
  df <- rdhamtadata:::varsel_af_lasa_csv(skriv_varsel_csv())
  expect_equal(unique(df$sni_version[df$period == "2025-12"]), "SNI 2007")
  expect_equal(unique(df$sni_version[df$period == "2026-01"]), "SNI 2025")
})

test_that("Riket = alla län + Ingen uppgift, per månad och näringsgren", {
  df <- rdhamtadata:::varsel_af_lagg_till_riket(rdhamtadata:::varsel_af_lasa_csv(skriv_varsel_csv()))
  riket <- df[df$regionkod == "00", ]
  expect_equal(unique(riket$region), "Riket")
  a <- riket[riket$period == "2025-12" & riket$sni_kod == "A", ]
  expect_equal(a$antal, 10L + 3L + 1L)
  j <- riket[riket$period == "2025-12" & riket$sni_kod == "J", ]
  expect_equal(j$antal, 100L + 0L + 2L)
  # Riket finns för varje månad/näringsgren som finns i data, och länens rader finns kvar
  expect_equal(nrow(riket), 4)
  expect_equal(sum(df$regionkod == "20"), 4)
})

test_that("fel antal kolumner och tom fil ger tydliga fel", {
  fil <- withr::local_tempfile(fileext = ".csv")
  writeLines(c("a,b", "1,2"), fil)
  expect_error(rdhamtadata:::varsel_af_lasa_csv(fil), "5 kolumner")
  expect_error(rdhamtadata:::varsel_af_lasa_csv(file.path(tempdir(), "finns_inte.csv")), "finns inte")
})

test_that("hamta_varsel_lan_af läser en angiven fil och cachar den under sessionen", {
  rdhamtadata::varsel_af_rensa_cache()
  withr::defer(rdhamtadata::varsel_af_rensa_cache())
  fil <- skriv_varsel_csv()
  df <- rdhamtadata::hamta_varsel_lan_af(fil = fil)
  expect_true("00" %in% df$regionkod)
  # andra anropet ska komma ur cachen: filen kan raderas utan att det märks
  unlink(fil)
  expect_equal(rdhamtadata::hamta_varsel_lan_af(fil = fil), df)
  expect_error(rdhamtadata::hamta_varsel_lan_af(fil = fil, hamta_ny = TRUE), "finns inte")
})

test_that("utan fil hämtas filen automatiskt via varsel_af_hamta_fil() och läses", {
  rdhamtadata::varsel_af_rensa_cache()
  withr::defer(rdhamtadata::varsel_af_rensa_cache())
  fil <- skriv_varsel_csv()
  anropad_med <- NULL
  testthat::local_mocked_bindings(
    varsel_af_hamta_fil = function(url, nedladdningsmapp, ...) { anropad_med <<- url; fil }
  )
  df <- suppressMessages(rdhamtadata::hamta_varsel_lan_af(url_urval = "https://exempel.se/urval"))
  expect_equal(anropad_med, "https://exempel.se/urval")
  expect_true("Riket" %in% df$region)
})

test_that("varsel_af_hamta_fil ger tydligt fel om skrapa saknas", {
  skip_if(requireNamespace("skrapa", quietly = TRUE) && requireNamespace("selenider", quietly = TRUE),
          "skrapa och selenider finns installerade")
  expect_error(rdhamtadata:::varsel_af_hamta_fil("https://exempel.se", tempdir()), "krävs")
})
