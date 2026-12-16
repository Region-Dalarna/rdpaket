# Lägg till ett diagram i rddiagramkatalog med hjälp av en Claude-chatt

Instruktion för dig som inte har Claude Code utan använder Claude i en vanlig chatt (claude.ai eller liknande). Claude i chatten kan **skriva funktionen** åt dig. Det den inte kan är det som kräver tillgång till din dator, SCB:s API:er eller GitHub: köra koden, generera dokumentationen, installera paketet och committa. De stegen gör du själv i RStudio, och de är samma varje gång.

Konventionerna för hur en diagramfunktion ska se ut finns i [`KONVENTIONER.md`](https://raw.githubusercontent.com/Region-Dalarna/rdpaket/main/packages/rddiagramkatalog/KONVENTIONER.md) i samma mapp som den här filen. Läs den gärna, men du behöver inte kunna den utantill: Claude får läsa den (se steg 1).

## Översikt

| Steg | Vem | Vad |
|---|---|---|
| 1 | Du + Claude i chatten | Få en färdig funktionsfil `R/diag_<namn>.R` |
| 2 | Du, i RStudio | Spara filen i repot och uppdatera repot |
| 3 | Du, i RStudio | Generera dokumentation (`document()`) och installera |
| 4 | Du, i RStudio | Testa funktionen på riktigt |
| 5 | Du, i RStudio | Höj versionen och lägg in en rad i NEWS |
| 6 | Du, i RStudio | Skapa exempelbild (valfritt) |
| 7 | Du, i RStudio | Committa och pusha |

Vill du hellre slippa steg 2–7 kan du skicka filen från steg 1 till Peter Möller, som gör resten (se längst ned).

## Steg 1: Få funktionen skriven av Claude

Starta en ny chatt. **Bifoga**:

1. `INSTRUKTION_TILL_CLAUDE_CHATT.md` (instruktionen som Claude följer; ligger i samma mapp som den här filen).
2. `KONVENTIONER.md` (ladda ner från länken ovan). Claude i chatten når oftast inte GitHub själv.
3. En eller två befintliga funktioner som liknar det du vill göra, från mappen `packages/rddiagramkatalog/R/` (t.ex. `diag_ledamoter_val_scb.R` för SCB-data eller `diag_hemtjanst_aldre_kolada.R` för Kolada). Claude härmar då stilen.
4. Ditt färdiga skript, om du har ett.

Skriv sedan till exempel:

```
Följ instruktionen i INSTRUKTION_TILL_CLAUDE_CHATT.md och hjälp mig lägga till ett nytt
diagram i rddiagramkatalog: <en mening om vad diagrammet ska visa>.
```

Claude ställer sedan de frågor den behöver (datakälla, tabell, regioner, tid, funktionsnamn m.m.) och lämnar tillbaka funktionsfilen, en NEWS-text och en checklista med stegen nedan, ifyllda med rätt namn och versionsnummer.

**Claude kan inte köra koden.** Funktionen är därför ett utkast tills du har testat den (steg 4). Hitta på inga tabellkoder: om Claude gissar en SCB-tabell eller ett Kolada-nyckeltal, kontrollera mot källan. Ber du Claude "kontrollera mot SCB" kan den ofta inte det, så räkna med att du verifierar.

Går något fel i steg 4: klistra in felmeddelandet i samma chatt, så rättar Claude. Be den alltid skicka hela filen på nytt, inte bara ändringarna.

## Steg 2: Lägg filen i repot

Repot ska ligga i din vanliga `gh`-mapp (`rdpaket`, ett monorepo med flera paket under `packages/`). Börja med att hämta det senaste, eftersom flera arbetar i samma repo:

```r
rddeploy::github_pull_lokalt_repo_fran_github("rdpaket")
```

Spara filen som `rdpaket/packages/rddiagramkatalog/R/<funktionsnamn>.R`. Öppna **projektet** `rdpaket` i RStudio.

## Steg 3: Dokumentation och installation

Claude i chatten kan inte skapa `man/*.Rd` och `NAMESPACE` på ett pålitligt sätt, men det gör R åt dig från roxygen-texten i funktionsfilen:

```r
roxygen2::roxygenise("packages/rddiagramkatalog")
```

Får du en varning om att en länk inte kunde slås upp: kör kommandot en gång till, då försvinner den.

Detta uppdaterar `NAMESPACE` (en ny rad `export(<funktionsnamn>)`) och skapar `man/<funktionsnamn>.Rd`. Kontrollera i Git-fliken att just de två ändringarna dök upp, plus din nya R-fil. Ändrades i stället många andra `.Rd`-filer (beror på en annan roxygen-version hos dig): ta bort de ändringarna (högerklicka > Revert) och behåll bara din nya fil, `NAMESPACE` och din nya `.Rd`.

**Nya paketberoenden:** använder funktionen ett R-paket som inte redan står under `Imports:` i `packages/rddiagramkatalog/DESCRIPTION`, lägg till det där (i alfabetisk ordning, ett per rad). Paket som är en del av rdpaket eller pxweb2r behöver också finnas under `Remotes:` om de inte redan gör det.

Installera sedan paketet så att du kan testa:

```r
remotes::install_local("packages/rddiagramkatalog", force = TRUE, upgrade = "never")
```

Starta om R-sessionen efteråt (Session > Restart R), annars kan du fortfarande köra den gamla versionen.

## Steg 4: Testa på riktigt

```r
library(rddiagramkatalog)
res <- diag_<namn>()          # utan argument: standardvärdena ska fungera
res[[1]]                      # visa diagrammet
```

Kontrollera:
- Funktionen går att köra **utan några argument**.
- Diagrammet ser rätt ut och siffrorna stämmer mot källan (jämför några värden på SCB:s/Koladas webbplats).
- Prova några andra parametrar, t.ex. annan `region_vekt` och flera år.
- Med `skriv_diagramfil = TRUE` och en `utmapp` skrivs en bildfil, och med `skriv_diagramfil = FALSE` skrivs inget.
- Funktionen skriver inte filer på oväntade ställen.

Du kan också se hur funktionen visas i katalogen med `rddiagramkatalog::diagramkatalog_utforska()`.

## Steg 5: Versionsnummer och NEWS

En ny funktion är en ny version av paketet. Gör detta **precis innan du committar**, efter att du uppdaterat repot, så att du inte krockar med någon annan:

1. **`packages/rddiagramkatalog/DESCRIPTION`:** höj sista siffran i `Version:` med ett (t.ex. `0.0.0.9146` blir `0.0.0.9147`). Ser du att någon annan redan höjt den sedan du började: ta deras siffra plus ett.
2. **`packages/rddiagramkatalog/NEWS.md`:** lägg en ny sektion **överst**, med samma versionsnummer:

   ```
   # rddiagramkatalog 0.0.0.9147

   * Ny `diag_<namn>()`: <vad diagrammet visar, från Claudes NEWS-förslag>.
   ```

Versionsnumret behövs för att andra datorer ska se att paketet har uppdaterats när de installerar om det.

## Steg 6: Exempelbild (valfritt)

Katalogen och diagramappen visar en exempelbild per funktion (`man/figures/<funktionsnamn>.png`). Den är tänkt att skapas av en schemalagd körning, men du kan skapa den själv direkt:

```r
source("packages/rddiagramkatalog/data-raw/skapa_exempeldiagram.R")
```

Skriptet skapar bara bilder som saknas, så det är ofarligt att köra. Vill du bara göra bilden för din funktion: sätt `bara_funktioner <- "diag_min_funktion"` före `source()`. Den nya bilden tas med i commiten nedan. Mer om bilder och tester finns i `UNDERHALL.md`.

## Steg 7: Committa och pusha

```r
rddeploy::github_commit_push(
  "rdpaket",
  commit_txt = "rddiagramkatalog 0.0.0.9147: nytt diagram <kort beskrivning>"
)
```

Avvisas din push med "fetch first" (någon annan har pushat under tiden) hanterar `github_commit_push()` det oftast själv. Annars: `rddeploy::github_synka("rdpaket")`. Se dokumentationen för `rddeploy`.

Före commit bör Git-fliken visa ungefär: din nya `R/<namn>.R`, `man/<namn>.Rd`, `NAMESPACE`, `DESCRIPTION`, `NEWS.md` och eventuellt bilden i `man/figures/`. Allt annat (t.ex. `Rplots.pdf`, `.Rhistory`) ska **inte** med.

## Alternativ: lämna över till Peter

Är du osäker på steg 2–7 räcker det att du skickar:

- den färdiga R-filen (efter att du testat den, eller med information om att den inte är testad),
- vilka paket den använder, och
- NEWS-förslaget från Claude.

Peter lägger in filen, genererar dokumentationen, höjer versionen, testar och pushar.

## Vanliga fallgropar

- **Funktionen kräver argument.** Alla parametrar måste ha standardvärden (se `KONVENTIONER.md`), annars fungerar inte katalogen och exempelbilderna.
- **Returnerar ett enskilt ggplot-objekt.** Det ska alltid vara en *namngiven lista*, även om det bara är ett diagram.
- **`library()` eller `source()` i funktionen.** Ska inte finnas; använd `paket::funktion()`.
- **Egna hex-färger.** Använd `rddiagram::diagramfarger()`. Behövs en ny färgskala läggs den till där, inte i diagramfunktionen.
- **Gammal data med nya årgångar (SCB CKM).** Spänner diagrammet över SCB:s metodbyte 2025, se avsnittet "CKM" i `KONVENTIONER.md`.
- **Installerat paket är gammalt.** Starta om R efter installationen, annars körs den gamla koden.
- **Skrev inte till filer som du trodde.** Standardmappen är `rdverktyg::utskriftsmapp()`; ange `utmapp` explicit när du testar.
