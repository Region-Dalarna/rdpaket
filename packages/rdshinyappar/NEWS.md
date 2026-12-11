# rdshinyappar 0.0.0.9014

* Nytt ljustema `"rymd"` (`sasongspynt_ljusteman()`) - matchar den
  ljusblå/rosa paletten `brp_plus` redan fick hårdkodad, så ingen
  färgskillnad uppstår när den appen migreras till `sasongspynt()`.

# rdshinyappar 0.0.0.9013

* `sasongspynt()`/`hamta_sasongsinstallning()` är nu per server, precis som
  Ikon/Beskrivning/Exkludering i rdadminportal redan var - samma app kan ha
  olika säsongspynt (eller inget alls) på den interna och publika kopian.
  `sasongspynt(app_namn)`s eget anrop ändras inte - den känner av sin egen
  server automatiskt (`intern_sasongspynt_server()`, samma värdnamnsknep som
  `skapa_telemetry()` redan använder). Kräver att `adminshiny.sasongspynt`
  har fått en `server`-kolumn (se `migrera_sasongspynt_per_server.sql` i
  `adminportal`, eller `skapa_sasongspynt_tabell.sql` för en ny tabell).

# rdshinyappar 0.0.0.9012

* Ny `sasongspynt()`-familj - steg 1 av att flytta styrningen av julpyntet
  (och framtida säsonger) till Adminportalen istället för hårdkodade
  argument i varje apps `ui.R`:
  - `sasongspynt_giltiga_sasonger()`: registry över giltiga säsonger (bara
    `"jul"` hittills). Enda stället en ny säsong behöver läggas till i kod.
  - `sasongspynt_figurer(sasong = NULL)`: katalog över figurer/rekvisita,
    taggade med vilken/vilka säsonger de hör till.
  - `sasongspynt_ljusteman(sasong = NULL)`: namngivna ljusslinge-färgteman
    (`standard`, `polis`, `guld`, `bla`) - inga fria hex-värden att skriva fel.
  - `sasongspynt_forhandsgranskning(figur)`: en genererad förhandsgransknings-
    bild (PNG, transparent bakgrund) per figur, för en visuell väljare i
    Adminportalen istället för bara ett namn i en dropdown.
  - `hamta_sasongsinstallning()`: läser appens rad ur `adminshiny.sasongspynt`
    (se `adminportal/setup/skapa_sasongspynt_tabell.sql` i `rdadminportal`
    0.0.0.9007, steg 2 - skrivsidan, `sasongspynt_koppla()`, ligger där).
  - `sasongspynt(app_namn)`: det nya anropet varje app så småningom byter
    till i sin `ui.R`, istället för `julspecial(figur = ...)` direkt. Läser
    säsong/figur/tema/standardläge från databasen och dispatchar till rätt
    motor (bara `julspecial()` hittills). Feltolerant som `skapa_telemetry()`
    - ingen databas, ingen rad, eller `sasong = "ingen"` ger bara `NULL`.

# rdshinyappar 0.0.0.9011

* Fix: hjulen på buss/lastbil/bil snurrade inte. `byggFordon()` roterade
  ekrarna med `f * 45` grader per bildruta, men hjulets 4 ekrar (ritade som
  fulla diametrar) har redan en symmetriperiod på 45 grader - en rotation
  på exakt det beloppet ger alltså identiska pixlar i alla 8 bildrutor.
  Cykelns hjul gjorde redan rätt (`fas * 22.5`, en halv symmetriperiod per
  bildruta) - samma ändring i `byggFordon()`. Verifierat genom att rendera
  och jämföra bildrutorna i headless Chrome före och efter.

# rdshinyappar 0.0.0.9010

* `julspecial()`: bytt ut rekvisitan `"gang_graf"` (en befolkningspyramid,
  som visade sig bli oläslig i den lilla skalan - enstaka pixelbreda staplar
  syns inte) mot `"gang_knyte"` - en bebis inslagen i en filt, en enklare och
  mycket tydligare form med bara ett fåtal stora färgblock. Testad i
  headless Chrome, både fristående och i sammanhang med tomten, mot två
  andra alternativ (en stork, en befolkningsikon med två personer) innan den
  valdes som tydligast.

# rdshinyappar 0.0.0.9009

* Fix: `julspecial()` visade ingen figur alls. `jsonlite::toJSON(figur)` utan
  `auto_unbox = TRUE` skrev ut `figur` som en JSON-array (`["cykel"]`) i
  stället för en sträng, vilket fick `namn.replace is not a function` att
  kasta i webbläsaren redan innan figuren hann ritas - snö, ljusslinga,
  luva och gran syntes fint, men ingen tomte/fordon.

# rdshinyappar 0.0.0.9008

* Ny `julspecial()`: delad julpynts-motor (snöfall, ljusslinga, tomteluva, gran,
  av/på-knapp) för alla appars `ui.R`. Temat på figuren som vandrar/kör förbi
  väljs per app med `figur` (`"cykel"`, `"buss"`, `"lastbil"`, `"bil"`,
  `"raket"`, eller en gående tomte med en rekvisita: `"gang_graf"`,
  `"gang_sack"`, `"gang_lykta"`, `"gang_portfolj"`, `"gang_bok"`,
  `"gang_platta"`, `"gang_pepparkakshus"`, `"gang_ingen"`), och ljusslingans
  färger kan sättas per app med `ljus_farger`. Bygger vidare på jul.R som
  togs fram i Cykelpotential.

# rdshinyappar 0.0.0.9007

* Nya standardvärden för `lagg_till_bakgrundskarta()`: `landsnamn = FALSE` (landsnamn
  som "Sverige" döljs) och `etikett_opacitet = 0.5` (diskret text). Ange
  `landsnamn = TRUE, etikett_opacitet = 1` för den tidigare texten.

* `lagg_till_bakgrundskarta()`: namnen på kartan visas nu på svenska som standard
  (ny parameter `sprak = "sv"`), t.ex. "Sverige" och "Norge" i stället för
  "Sweden" och "Norway". Där svenskt namn saknas används engelska och därefter
  ortens eget namn. `sprak = "en"` ger engelska namn, `sprak = NULL` stilens
  originaltext.

---

# rdshinyappar 0.0.0.9006

* `lagg_till_bakgrundskarta()`: ny parameter `landsnamn`. Med `landsnamn = FALSE`
  döljs landsnamn (t.ex. "Sweden") medan övrig text finns kvar.

---

# rdshinyappar 0.0.0.9005

* `lagg_till_bakgrundskarta()`: `etiketter = "orter"` ger bara namn på orter,
  städer, län och länder (inga vägnamn, vattennamn eller flygplatser), och den
  nya parametern `etikett_opacitet` (0-1) tonar ner texten utan att ta bort
  den, t.ex. `lagg_till_bakgrundskarta(etiketter = "orter", etikett_opacitet = 0.5)`.

---

# rdshinyappar 0.0.0.9004

* Ny funktion `lagg_till_bakgrundskarta()`: en ljus, neutral bakgrundskarta
  (OpenFreeMap Positron, gratis, utan API-nyckel) för leaflet-kartor, att
  använda i `renderLeaflet()` i stället för `addProviderTiles()`. MapLibre GL
  JS som kartan behöver följer med paketet (`inst/leaflet-maplibre`), så
  inget hämtas från något CDN. Samma funktion som i rddiagram, så att
  apparna inte behöver rddiagram och dess beroenden. Paketet importerar nu
  `htmltools` och `htmlwidgets` (följer redan med `leaflet`).

---

# rdshinyappar 0.0.0.9002

* `df_till_sf()` fungerar nu med sf 1.1-3. Geometri som RPostgres levererar
  med klassen `pq_geometry` görs om till WKB innan tolkningen, eftersom sf:s
  metod för `pq_geometry` har ett stavfel som från sf 1.1-3 ger felet
  "object(s) should be of class 'sfg'" (r-spatial/sf#2625).

---

# rdshinyappar 0.0.0.9001

Versionsbump utan innehållsändring (för att `remotes`/`pak`
tillförlitligt ska upptäcka uppdateringar i det här monorepot).

---

# rdshinyappar 0.0.0.9000

Första versionen. Utbrutet ur `func_shinyappar.R` i
`Region-Dalarna/funktioner` – paketet innehåller exakt de funktioner som
låg i den filen.

## Lösenord (`~/.Renviron`)

* `shiny_set_password()`, `shiny_get_password()`, `shiny_delete_password()`,
  `shiny_list_passwords()`.
* `shiny_delete_password()` kör nu även `Sys.unsetenv()` så att det gamla
  värdet inte ligger kvar i den aktiva sessionen efter borttagning.
* Gemensam namnvalidering bruten ut till `intern_kontrollera_service()`.

## Databas

* `shiny_uppkoppling_skriv()`, `shiny_uppkoppling_las()` – delar nu intern
  hjälpare `intern_shiny_uppkoppling()`; anslutningsfel går till `message()`
  i stället för `print()`.
* `shiny_db_list()` – oförändrad.
* `df_till_sf()` – `st_crs()` kvalificeras nu som `sf::st_crs()`; `sf` ligger
  i `Suggests` med `requireNamespace()`-vakt.

## Telemetri (`shiny.telemetry`)

* `skapa_telemetry()`, `telemetri_ui()`, `telemetri_server()`,
  `hamta_telemetri_data()`, `hamta_telemetri_appar()`,
  `hamta_telemetri_heatmap_alla()`, `hamta_telemetri_handelser()`.
* Sessionsstart-aggregeringen bruten ut till
  `intern_sessionsstart_per_veckodag_timme()` (delades av tre funktioner).
* `hamta_telemetri_data()`: `tom_tabell()` byggde alltid en tvåkolumnsram –
  gav fel för `per_veckodag_timme` (tre kolumner) när perioden var tom.
  Använder nu `length(kol_namn)`.
