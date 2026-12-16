# Underhåll av rddiagramkatalog: tester, exempelbilder och den årliga omgörningen

Det här dokumentet beskriver det återkommande underhållet av paketet: hur man testar att diagramfunktionerna fungerar, hur man lägger till eller byter ut exempelbilder, och hur den årliga omgörningen av alla bilder går till. Reglerna för hur en ny diagramfunktion ska skrivas finns i [`KONVENTIONER.md`](KONVENTIONER.md), och en steg-för-steg-instruktion för kollegor i [`LAGG_TILL_DIAGRAM_MED_CLAUDE_CHATT.md`](LAGG_TILL_DIAGRAM_MED_CLAUDE_CHATT.md).

## Översikt

| Vad | När | Hur | Rör repot? |
|---|---|---|---|
| Enhetstester | Vid varje ändring | `devtools::test()` | Nej |
| Rökningstest av alla funktioner | Regelbundet, t.ex. varje månad, och efter större uppdateringar | `data-raw/smoketest_diagram.R` | Nej |
| Exempelbild för en ny funktion | När den saknas | `data-raw/skapa_exempeldiagram.R` (skapar bara saknade) | Ja, en ny png |
| Byte av enskild bild | Vid behov | `bara_funktioner` + `skriv_over_befintliga_bilder` | Ja, en ändrad png |
| Omgörning av alla bilder | En gång per år | `skriv_over_befintliga_bilder <- TRUE` | Ja, ca 14 MB |

Alla skript körs från roten av din lokala klon av `rdpaket`, med rdpaket som projekt i RStudio, och efter att du installerat om `rddiagramkatalog` (och beroendepaketen du ändrat) och startat om R:

```r
remotes::install_local("packages/rddiagramkatalog", force = TRUE, upgrade = "never")
```

## 1. Tester

### 1.1 Enhetstester

Mappen `tests/testthat` innehåller automatiska tester som **inte behöver nätverk, SCB eller G:**. De körs med

```r
devtools::test("packages/rddiagramkatalog")
# eller, utan devtools:
testthat::test_local("packages/rddiagramkatalog")
```

- `test-konventioner.R` kontrollerar reglerna i `KONVENTIONER.md` för **alla** exporterade `diag_*()`/`karta_*()`-funktioner: gemena namn, alla parametrar med standardvärde, och inga `library()`, `require()`, `p_load()` eller `setwd()`. Några äldre funktioner som fortfarande anropar `source()` eller `install.packages()` står som kända undantag i testfilen. Listorna ska bara bli kortare: en **ny** funktion som bryter mot en regel ger ett testfel, och åtgärdar du ett undantag ska du ta bort det ur listan (testet säger till).
- `test-bas-syss-bransch.R` och `test-varsel.R` är exempel på hur en enskild diagramfunktion testas mot påhittad data. Mönstret: mocka datahämtningen (`testthat::local_mocked_bindings(..., .package = "rdhamtadata")` eller `"pxweb2r"`), bygg ett litet dataset där alla summor går att räkna ut för hand, kör funktionen med `skriv_diagramfil = FALSE` och jämför `res[[1]]$data` och titeln med det du förväntar dig. Gör ett sådant test när du lägger till en funktion med egen beräkningslogik (förändring, procent, sortering, urval av månader).
- Testresultat som skrivs till `tests/testthat/_problems/` och `testthat-problems.rds` ska inte committas (de ligger i `.gitignore`).

### 1.2 Rökningstest av alla funktioner

Enhetstesterna körs mot påhittad data och upptäcker därför inte att SCB flyttat en tabell, att en kolumn bytt namn eller att ett paket ändrat beteende. Det gör rökningstestet: det **kör varje diagramfunktion med standardvärden mot verkliga data** och rapporterar vilka som fungerar. Det sparar ingen bild och ändrar inget i repot.

```r
source("packages/rddiagramkatalog/data-raw/smoketest_diagram.R")
```

Varje funktion körs med `skriv_diagramfil = FALSE` (och motsvarande för leaflet och Excel), resultatet kontrolleras (en namngiven lista vars första element är ett ggplot- eller leaflet-objekt, och ggplot-objektet ritas faktiskt upp så att ritfel upptäcks), och körtiden mäts. Allt som skrivs under körningen hamnar i en tillfällig mapp.

**Statusar**

| Status | Betyder |
|---|---|
| `OK` | Funktionen kördes, resultatet följer konventionen och inget oväntat hände |
| `VARNING` | Funktionen kördes men gav varningar, eller skrev filer trots att den bett om att inte göra det |
| `FEL` | Funktionen kraschade, gav fel resultat eller tog längre tid än `timeout_per_funktion` |

**Inställningar** sätts före `source()` och är alla valfria:

```r
bara_funktioner <- "varsel|bas_syss"   # reguljärt uttryck, eller en vektor med exakta funktionsnamn
timeout_per_funktion <- 300            # sekunder per funktion (standard 300)
logg_mapp <- "G:/skript/loggar"        # där resultatet sparas som csv (standard: tillfällig mapp)
skicka_till_teams <- TRUE              # sammanfattning till Teams (kräver teams-webhook, se rdverktyg)
teams_typ <- "test"                    # "test" (standard), "produktion" eller "personlig"
source("packages/rddiagramkatalog/data-raw/smoketest_diagram.R")
```

Resultatet skrivs som en sammanfattning i konsolen (antal OK/VARNING/FEL, felmeddelanden, de långsammaste funktionerna och vilka funktioner som saknar exempelbild), sparas som en csv-fil (`smoketest_rddiagramkatalog_<datum>.csv`, så att körningar går att jämföra över tid) och finns kvar i objektet `smoketest_resultat`.

**Kör det på en maskin som har det funktionerna behöver** (internet, G:-enheten, databasen och för varselfunktionen en webbläsare med paketet skrapa). Funktioner som kräver något maskinen saknar rapporteras som `FEL` med felmeddelandet, så en körning på din vanliga dator ger med flit några FEL som egentligen bara betyder "G: saknas här". Jämför med en tidigare körning på samma maskin.

**Hur ofta?** Själva körningen tar grovt 10–25 minuter för cirka 150 funktioner (mät första gången och skriv in tiden här), och belastningen är mest väntan på API:er. Rimligt är en gång i månaden, schemalagt på samma maskin som den schemalagda bildgenereringen, med `skicka_till_teams <- TRUE` så att fel syns utan att någon behöver komma ihåg att titta. Kör också efter större uppdateringar av `rddiagram`, `rdverktyg`, `rdhamtadata` eller något av de paket som funktionerna bygger på.

**Vid ett FEL:**

1. Kör funktionen själv (`rddiagramkatalog::diag_x()`) och läs felmeddelandet i sin helhet.
2. Vanliga orsaker: en SCB-tabell har bytt kod eller variabelnamn (kontrollera tabellen på scb.se), en källa ligger nere tillfälligt (kör om), eller ett paket har ändrat beteende.
3. Rätta funktionen enligt `KONVENTIONER.md`, och lägg gärna till ett enhetstest som hade upptäckt felet.

## 2. Exempelbilder

Varje funktion har en exempelbild, `man/figures/<funktionsnamn>.png`, som visas i hjälpsidan och i `diagramkatalog_utforska()`. Bilden ritas med funktionens standardvärden, första diagrammet i resultatlistan, och med funktionens egna mått (normalt 12 × 7 tum, ca 1000 pixlar bred) så att den ser ut som de filer funktionen själv skriver. Kartor med leaflet får en png (ögonblicksbild via `webshot2`) och en html-fil.

Alla skript nedan skapar bilderna i `packages/rddiagramkatalog/man/figures` (relativt mot repots rot) och kopierar dem också till det installerade paketet, så `diagramkatalog_utforska()` visar dem direkt utan ominstallation.

### 2.1 Lägga till en bild som saknar

Det här är normalfallet när en ny funktion lagts till. Skriptet skapar **bara bilder som saknas** och hoppar över resten, så det är ofarligt att köra:

```r
source("packages/rddiagramkatalog/data-raw/skapa_exempeldiagram.R")
```

Vill du bara göra bilden för din nya funktion:

```r
bara_funktioner <- "diag_min_nya_funktion"
source("packages/rddiagramkatalog/data-raw/skapa_exempeldiagram.R")
```

Committa sedan den nya filen (`man/figures/<funktionsnamn>.png`) tillsammans med funktionen. Den schemalagda bildgenereringen (se 2.4) skapar saknade bilder automatiskt, så om du inte gör det själv dyker bilden upp av sig själv inom ett par dagar, men bara om funktionen går att köra på den maskinen.

### 2.2 Byta ut en enskild bild

Behöver bilden göras om (diagrammet har ändrats, eller bilden visar något som inte längre stämmer), ange funktionen och att befintliga bilder ska skrivas över:

```r
bara_funktioner <- "diag_varsel_lan_af"           # ett funktionsnamn
# bara_funktioner <- c("diag_a_scb", "diag_b_scb") # flera, exakta namn
# bara_funktioner <- "varsel|bas_syss"             # eller ett reguljärt uttryck
skriv_over_befintliga_bilder <- TRUE
source("packages/rddiagramkatalog/data-raw/skapa_exempeldiagram.R")
```

Skriptet skriver ut vilka funktioner det kör och en sammanfattning. Funktioner som misslyckas behåller sin gamla bild. Granska bilden (öppna filen eller titta i `diagramkatalog_utforska()`) innan du committar.

### 2.3 Om du vill göra det för hand

För en enskild funktion utan skriptet, med samma mått som skriptet använder:

```r
fn <- "diag_varsel_lan_af"
res <- do.call(fn, list(skriv_diagramfil = FALSE))
skrivinfo <- attr(res[[1]], "skrivinfo")
bredd <- skrivinfo$diagramfil_bredd %||% 12
ggplot2::ggsave(file.path("packages/rddiagramkatalog/man/figures", paste0(fn, ".png")),
                res[[1]], width = bredd, height = skrivinfo$diagramfil_hojd %||% 7, dpi = 1000 / bredd)
```

### 2.4 Den schemalagda bildgenereringen

`data-raw/schemalagd_bildgenerering.R` körs regelbundet på en maskin med G:-enheten och databasen. Den hämtar senaste koden, installerar paketen, kör `skapa_exempeldiagram.R` och committar och pushar nya bilder. Den **skapar bara saknade bilder och skriver aldrig över befintliga**, så den påverkar inte den årliga omgörningen och får inte heller repot att växa i onödan.

## 3. Den årliga omgörningen av alla bilder

Bilderna behöver inte göras om ofta. En gång per år räcker för att de ska följa aktuell data, nuvarande färger och utseende, och körningen fungerar samtidigt som ett test av att alla skript fortfarande går att köra. Bilderna är binära filer och varje version stannar för alltid i git-historiken, så en omgörning av alla bilder (ca 14 MB) ska därför bara committas **en gång per år**, inte vid varje liten ändring. Behöver en enskild bild bytas under året, använd 2.2.

**Checklista**

1. **Förbered.** `git pull --rebase` (eller `rddeploy::github_pull_lokalt_repo_fran_github("rdpaket")`), installera om de berörda paketen (`remotes::install_local(...)`, se överst) och starta om R. Kör på en maskin med G:-enheten, databasen och en webbläsare, annars blir en del funktioner `FEL`.
2. **Kör rökningstestet först** (avsnitt 1.2) och åtgärda eller notera de funktioner som är `FEL`. Då vet du i förväg vilka bilder som inte går att göra om.
3. **Gör om alla bilder:**
   ```r
   skriv_over_befintliga_bilder <- TRUE
   source("packages/rddiagramkatalog/data-raw/skapa_exempeldiagram.R")
   ```
   Det tar ungefär lika lång tid som rökningstestet. Skriptet skriver ut en sammanfattning med antal skapade bilder och vilka som misslyckades. Misslyckade funktioner behåller sin gamla bild.
4. **Granska.** Titta på ett urval av bilderna (särskilt de som ändrats mest) och kontrollera att inget ser trasigt ut. I Git-fliken i RStudio syns hur många filer som ändrats.
5. **Committa allt i en enda commit och pusha:**
   ```r
   rddeploy::github_commit_push("rdpaket", commit_txt = "rddiagramkatalog: årlig omgörning av alla exempelbilder <årtal>")
   ```
   Avvisas pushen ("fetch first") hanterar `github_commit_push()` det oftast själv, annars `rddeploy::github_synka("rdpaket")`.
6. **Notera datumet** för omgörningen, t.ex. i `NEWS.md` under nästa versionshöjning, så att det syns när den senast gjordes.

## 4. Felsökning

| Symptom | Orsak och åtgärd |
|---|---|
| `Hittar inte mappen med indata: G:/...` | Maskinen saknar G:-enheten. Kör på en maskin som har den. |
| Karta saknar bild (`karta_lf_*`) | `webshot2` och Chrome/Chromium krävs för png-ögonblicksbilden. Installera `webshot2`. |
| Varselfunktionen: `Paketet skrapa krävs` | Installera `skrapa` och `selenider`, eller ange en nedladdad CSV med `fil`. På Linux: sätt `SKRAP_EDGE_PATH=/usr/bin/google-chrome`. |
| Bildtexten är avklippt i bilden | Bilden har ritats smalare än 12 tum. Använd skripten ovan (som ritar med funktionens egna mått), inte en egen `ggsave()` med annan bredd. |
| Bilden visas inte i `diagramkatalog_utforska()` | Skriptet kopierar bilderna till det installerade paketet. Saknas det installerade paketet: installera och kör om, eller installera om paketet efter att bilden committats. |
| Ändringar i `man/figures/` syns inte efter pull | Installera om paketet. Bilderna kopieras in vid installation. |
