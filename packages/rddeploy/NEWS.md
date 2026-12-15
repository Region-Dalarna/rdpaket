# rddeploy 0.0.0.9046

- `github_synka()`: två synkar inom samma sekund kraschade på en redan existerande backup-tagg; taggnamnet görs nu unikt.

# rddeploy 0.0.0.9045

- Ny `github_synka()` (och `github_synka_analytikernatverket()`) för när lokalt repo och GitHub hamnat i
  otakt (push avvisas med "fetch first"): hämtar, visar nya respektive opushade commits, och snabbspolar,
  rebasar (standard) eller mergar ihop historikerna och pushar. Sätter en lokal backup-tagg först, stannar
  vid osparade ändringar, avbryter en konfliktad rebase och provar merge så att konflikten kan lösas med
  `github_los_konflikt()`, och använder aldrig `--force`. `bara_visa = TRUE` visar bara läget.
- `github_commit_push()`: avvisas pushen för att GitHub fått nya commits under tiden körs `github_synka()`
  en gång och pushen görs om.

# rddeploy 0.0.0.9034

- Nya Shiny-appar får nu `sasongspynt(app_namn = ...)` inbakat i `ui.R` direkt
  från scaffoldingen, precis som telemetrin redan var - styrs helt från
  Adminportalen (säsong, figur, ljusslinge-tema, på/av), ingen kodändring
  eller omdeploy behövs för att sätta på ett säsongspynt senare.
  `library(rdshinyappar)` är nu alltid med i `global.R`/`_dependencies.R`
  (tidigare bara när `telemetri = TRUE`) eftersom `sasongspynt()` behöver
  paketet oavsett. `intern_pat_for_telemetri()` döpt om till
  `intern_pat_for_rdshinyappar()` eftersom GitHub-token numera alltid krävs,
  inte bara vid telemetri.

# rddeploy 0.0.0.9033

- Varningen om en för lång app-beskrivning (över 120 tecken) pekar nu på `shinyapp_beskrivning_satt("appnamn")` med appens
  verkliga namn, så att beskrivningen går att korta ner i efterhand.

# rddeploy 0.0.0.9032

- Mallarna `deploy.yml` och `avpublicera.yml` (Shiny-appar) är korta: de anropar bara serverns skript
  `shiny_deploy.sh` respektive `shiny_avpublicera.sh` (serverdrift), som gör allt efterarbete på servern:
  `touch restart.txt` (appens R-processer byts ut vid nästa besök, ingen omstart av hela Shiny Server vid deploy),
  landningssida, app-lista och, vid avpublicering, borttagning och omstart. Tidigare låg stegen i varje apps
  workflow och en publicering av flera appar gav en omstart av hela servern per app.
- Ny `shinyapp_uppdatera_workflows()` för att föra ut de nya workflows till befintliga app-repon (torrkörning
  som standard; hoppar över repon med ohanterade ändringar eller en `deploy.yml` som inte kommer från mallen).
  Kör den först när serverdrift med `shiny_avpublicera.sh` är utrullat på båda servrarna.

# rddeploy 0.0.0.9031

- Byggkontrollen i `shinyapp_skapa_med_github_repo()` (Windows) körs nu bara om något av paketen, eller deras
  beroenden, saknar färdig binär på CRAN för aktuell R-version. Då avbryts funktionen, innan något skapas,
  om Rtools saknas eller ligger i en sökväg med mellanslag, och meddelandet nämner vilka paket det gäller.
  Finns binärer för allt behövs ingen Rtools och kontrollen släpper igenom.

# rddeploy 0.0.0.9030

- `shinyapp_skapa_med_github_repo()` på Windows: CRAN-paketen installeras i första hand som färdiga binärer
  (`renv::install(type = "binary")`), så att Rtools inte behövs. Misslyckas det (t.ex. att en binär saknas) provas
  vanlig installation som bygger från källkod. Orsak: `systemfonts`, `gdtools` och `ggiraph` byggdes från källkod
  och kompileringen föll på en dator utan användbar Rtools, trots att binärer finns på CRAN.

# rddeploy 0.0.0.9029

- Byggkontrollen (se 0.0.0.9028) varnar inte längre för "fel Rtools-version" - jämförelsen byggde på ett antagande
  om att varje R-version har en egen Rtools, vilket inte stämmer. Kvar är kontrollen av mellanslag i sökvägen.

# rddeploy 0.0.0.9028

- `shinyapp_skapa_med_github_repo()` kontrollerar byggverktygen (Rtools) på Windows innan något skapas. Ligger Rtools
  i en sökväg med mellanslag (t.ex. `C:/Program Files/rtools45`) avbryts funktionen med ett tydligt meddelande
  i stället för ett kompileringsfel efter flera minuter (`systemfonts`, `gdtools` och `ggiraph` byggs från
  källkod och går då inte att kompilera).
  Kontrollen kan stängas av med `options(rddeploy.hoppa_byggkontroll = TRUE)`.

# rddeploy 0.0.0.9027

- Mallen `global.R` (`shinyapp_skapa_med_github_repo()`) sätter `options(shiny.sanitize.errors = !interactive())`:
  inga R-fel visas för användaren på servern (felet hamnar ändå i appens logg, se Adminportalen), men de visas i
  klartext när appen körs lokalt i RStudio.

# rddeploy 0.0.0.9026

- `shinyapp_skapa_med_github_repo()`: `_dependencies.R` får nu `library(rdshinyappar)` (tillsammans med
  `library(shiny.telemetry)`) när `telemetri = TRUE`, så att `renv::snapshot()` aldrig missar paketet.
- Saknas GitHub-token avbryter funktionen nu direkt, innan något skapas, med ett tydligt felmeddelande.
  Tidigare användes en tyst reserv, så `rdshinyappar` installerades inte och appen kraschade vid start.
  Använd `telemetri = FALSE` för att skapa en app utan telemetri och utan token.

# rddeploy 0.0.0.9025

- `analysrapport_publicera(html_fil = )` använder som standard beskrivningen i
  repots `hero_image.html` (utan att du anger `beskrivning`). Versionen höjd så
  att det går att se om den nya koden är installerad (`packageVersion("rddeploy")`).

# rddeploy 0.0.0.9024

## Webbrapporter heter nu analysrapporter

- `webbrapport_publicera()`, `webbrapport_avpublicera()` och
  `skapa_webbrapport_github()` heter nu `analysrapport_publicera()`,
  `analysrapport_avpublicera()` och `skapa_analysrapport_github()` (utan
  gamla namn, de hann aldrig användas). Mallmappen heter `inst/templates/analysrapport/`.

## Analysrapporter: migrering från GitHub Pages till Shinyservern

- **`analysrapport_gor_publicerbar(rapport_repo, deploynamn = NULL)`** (ny): lägger
  `deploy.yml` och `avpublicera.yml` i ett befintligt rapportrepo och skriver
  vid behov `.rapport_deploy_namn` (deploynamnet styr källfilen `<namn>.html`,
  servermappen/adressen och namnet på landningssidan). Skriver inte över
  workflow-filer som skiljer sig från mallen utan `skriv_over = TRUE`.
- **`analysrapport_beskrivning_satt(rapport_repo, beskrivning)`** (ny): skriver en
  `<meta name="description">` överst i rapportens `hero_image.html`.
  Landningssidans generator läser den ur den publicerade htmlen och visar den
  på rapportens kort. `NA`/`""` tar bort den.
- **`analysrapport_publicera()`**: ny parameter `tillat_annan_branch` - publik
  publicering från en annan branch än main/master kräver nu bekräftelse (intern
  publicering för granskning från valfri branch är alltid tillåten). Ny
  parameter `aven_om_html_aldre`: stoppar om htmlen är äldre än rapportens
  Rmd/qmd (60 sekunders tolerans, eftersom git inte bevarar filtider). Kontrollerar
  också att `deploy.yml` och `<deploynamn>.html` finns innan något pushas.
- **`analysrapport_publicera(html_fil = )`**: publicerar en angiven html-fil
  (t.ex. från `publicera_rapporter/docs` under migreringen) i stället för den
  som ligger i repot. Filen kopieras till `<deploynamn>.html` och committas.
- **`analysrapport_html_beskrivning_satt(html_fil, beskrivning)`** (ny): lägger
  in (eller ersätter/tar bort) beskrivningen direkt i en färdigknittad html,
  utan omknittning. `analysrapport_publicera(html_fil =, beskrivning = )` gör
  det i samma steg; utan `beskrivning` används den i repots `hero_image.html`.
- **Mall `deploy.yml`**: en mapp `underrapporter/` i repot följer med vid deploy
  och hamnar under rapportens adress, utan eget kort på landningssidan.

# rddeploy 0.0.0.9022

## Ny funktion: `landningssida_publicera()`

Landningssidan (repot `landningssida`) är ingen vanlig Shiny-app - till
skillnad från en app som hör hemma på en enda server ska den normalt
publiceras till **både** publik och intern server, och har därför
medvetet ingen `_publicering_till_server.yml`. Att köra
`shinyapp_publicera()` två gånger manuellt med olika `target` funkar, men
är lätt att glömma hälften av.

`landningssida_publicera(target = c("publik", "intern"))` gör det i ett
anrop - en tunn wrapper som loopar över target och anropar
`shinyapp_publicera("landningssida", target = t)` för varje. Ingen ändring
av `shinyapp_publicera()` själv, så vanliga Shiny-appars beteende (enda
target, läst från `_publicering_till_server.yml`) påverkas inte.

Skriver också ut landningssidans faktiska URL per target
(`shiny.regiondalarna.se` publikt, `samhallsanalys.ltdalarna.se` internt -
hämtat från `publik/` respektive `intern/generera_landningssida.sh` i
repot), eftersom de skiljer sig från både `intern_shiny_host()` och
`intern_portal_host()`.

# rddeploy 0.0.0.9021

## Fix: nya Shiny-appar med telemetri saknade `rdshinyappar` i renv.lock

`intern_scaffold_renv()` installerade aldrig `rdshinyappar` (GitHub-paketet
som `skapa_telemetry()`/`telemetri_ui()`/`telemetri_server()` kommer från,
och som genererad `global.R` alltid gör `library(rdshinyappar)` på när
`telemetri = TRUE`, standardvärdet). Paketlistan som installerades innehöll
bara CRAN-paket, och `renv::install()` tvingades till ren CRAN-källa via
`RENV_CONFIG_REPOS_OVERRIDE`.

Konsekvensen: `renv::snapshot()` hoppade tyst över `rdshinyappar` (bara en
informationsrad, inget fel), så `renv.lock` för en nyskapad app saknade
paketet helt. `renv::restore()` - som den genererade READMEn ber om efter
klon - installerade då aldrig `rdshinyappar`, och appen kraschade direkt på
`library(rdshinyappar)` i `global.R`. Det här drabbade hela appen, inte
bara telemetri, eftersom `telemetri = TRUE` är standard.

`intern_scaffold_renv()` installerar nu `rdshinyappar` explicit från
`Region-Dalarna/rdpaket/packages/rdshinyappar` innan `renv::snapshot()`
körs, när `telemetri = TRUE`. Verifierat genom en riktig
`renv::init()`/`install()`/`snapshot()`/`restore()`-körning mot en
genererad `global.R` - `rdshinyappar` hamnar nu korrekt i `renv.lock` som
en GitHub-källa.

# rddeploy 0.0.0.9020

## Nya Shiny-appar kan ange en beskrivning för landningssidans kort

`shinyapp_config()`/`shinyapp_skapa_med_github_repo()` har fått en ny
parameter `beskrivning` (sist, bakåtkompatibel). Anges den skrivs raden
`APP_BESKRIVNING <- '...'` in i den genererade `ui.R` direkt vid toppen av
filen (annars en bortkommenterad påminnelse) - landningssidans generator i
`Region-Dalarna/landningssida` läser raden och visar texten på appens kort
i stället för webbadressen.

Citattecken väljs automatiskt: enkla som standard, dubbla om texten
innehåller en apostrof, och om texten då också innehåller dubbla
citattecken byts de inre förekomsterna mot ett typografiskt citattecken.
Text med backslash eller radbrytning avvisas (landningssidans regex klarar
inte det); text längre än ca 120 tecken ger en varning men stoppar inte.

Ny funktion `shinyapp_beskrivning_satt(appnamn, beskrivning, lokal_root)`
sätter eller uppdaterar raden i en redan skapad apps `ui.R` lokalt - letar
upp en aktiv `APP_TITEL`-rad att infoga efter, eller stoppar med instruktion
om ingen sådan rad finns. Skriver bara lokalt, committar/pushar/publicerar
ingenting.

---

# rddeploy 0.0.0.9015

## Fix: `anv_fornamn_efternamn_hamta()` gav tyst `NA` - `ConvertTo-Json` escapade inte icke-ASCII trots allt

0.0.0.9014 löste krasch-problemet (bekräftat: ingen krasch längre), men
funktionen gav fortfarande bara `NA` tillbaka, helt tyst. Fick äntligen se
den riktiga, obearbetade raden PowerShell skickade tillbaka genom att be
användaren köra ett diagnostik-skript direkt i R:

```
"Möller Peter /Regional utvecklingsförvaltning /Falun"
```

(visades som `M�ller ... f�rvaltning` i konsolen - mojibake.) Två saker
bekräftades här:

1. `ConvertTo-Json` escapar **inte** alltid icke-ASCII-tecken till
   `\uXXXX` som antaget i 0.0.0.9011-9013 - beror på PowerShell-
   version/JSON-serialiserare. På den här datorn kom texten rakt av, och
   R:s `system2(stdout = TRUE)` läste PowerShells pipe via Windows egen
   kodsida i stället för rätt bytes - exakt samma grundproblem som
   `anv_fornamn_efternamn_hamta()` haft från början, fast nu via
   `ConvertTo-Json` i stället för den ursprungliga byte-tabellen.
2. Ett riktigt `FullName`-värde innehåller mer än bara namnet - t.ex.
   `"Efternamn Förnamn /Avdelning /Ort"`. Städlogiken (som redan klipper
   vid första icke-bokstavstecknet) hanterar detta korrekt, verifierat
   med exakt den här strängen i ett nytt test.

Bytt transportformat till en **kommaseparerad lista med teckenkoder**
(t.ex. `"77,246,108,108,101,114 ..."`) i stället för Base64 eller JSON.
Rena decimala siffror och kommatecken är ASCII som ingen kodsida kan
förvanska, och bygger inte på att PowerShells JSON-serialiserare beter
sig på ett visst sätt. R bygger tillbaka den riktiga UTF-8-strängen
själv med `intToUtf8()` (bas-R, inget nytt beroende). `[int]`/`[char]` är
typkonverteringar till core-typer, inte metodanrop - fungerar därför även
i Constrained Language Mode (se 0.0.0.9011). `jsonlite` behövs inte längre
och tas bort som beroende.



## Fix: `anv_fornamn_efternamn_hamta()` - bytt till `stringr`, samma bibliotek som den fungerande `func_API.R`-versionen

Läste den ursprungliga `anv_fornamn_efternamn_hamta()` i
`Region-Dalarna/funktioner/func_API.R` (den version som alltid fungerat på
riktiga Windows-datorer, inklusive användarens egen). Den städar namnet med
`stringr`s funktioner (`str_remove()`, `str_squish()`, `str_replace()`) -
**inte** base R:s `sub()`/`trimws()`, som rddeploy-versionen av misstag
byggt om till genom flera omskrivningar.

Det visade sig vara den faktiska, avgörande skillnaden. Verifierat genom
att mata medvetet TRASIGA UTF-8-bytes (en ofullständig multi-byte-sekvens -
inte bara giltig UTF-8 under fel lokal, som 0.0.0.9012 adresserade) in i
båda varianterna:

- Base R:s `trimws()`/`sub(perl = TRUE)` **kraschar direkt** med exakt
  `"input string 1 is invalid UTF-8"` - felet som rapporterats upprepade
  gånger genom 0.0.0.9009, 9011, 9012 och 9013, trots riktade fixar varje
  gång (byte-tabell, `[Console]::OutputEncoding`, `ConvertTo-Json`,
  `perl = TRUE`).
- `stringr`/`stringi` (byggt på ICU) **kraschar aldrig** på samma indata -
  i värsta fall blir resultatet ett namn med något enstaka tecken fel, inte
  ett stopp.

`stringr` läggs till som ett nytt Imports-beroende. De tidigare,
riktade fixarna (`Get-CimInstance`, `ConvertTo-Json` för Constrained
Language Mode-kompatibilitet, den yttre `tryCatch()`-säkerhetsnätet) står
kvar - det här byter bara ut själva textstädningen mot det bibliotek som
redan är bevisat pålitligt för uppgiften.



## Fix: `anv_fornamn_efternamn_hamta()` - hittade den SISTA, ovaktade `trimws()`-raden

Exakt samma fel som i 0.0.0.9012 kom tillbaka en gång till, oförändrat,
trots den fixen. Anledningen: `perl = TRUE`-omläggningen i 0.0.0.9012
skyddade bara **innanför** `intern_namn_fran_json()` - men raden som
faktiskt kraschade låg ett steg tidigare, i `anv_fornamn_efternamn_hamta()`
själv (`namn_raw <- res[nzchar(trimws(res))]`), på PowerShells **råa**
utdata innan den ens hunnit JSON-tolkas. Den raden var aldrig skyddad av
något av de tidigare försöken.

Det här felet har nu dykt upp på tre olika ställen över fyra
releaser (0.0.0.9009, 9011, 9012, 9013), trots en riktad fix varje gång.
I stället för att jaga nästa tänkbara ställe det kan dyka upp på, lindas
nu **hela** PowerShell-anropet och all efterbehandling i en enda
`tryCatch()` i `anv_fornamn_efternamn_hamta()` (utbruten till en intern
hjälpfunktion, `intern_fornamn_efternamn_powershell()`). Funktionen kan nu
inte krascha överhuvudtaget - vid ett oväntat fel, var det än sitter, ges
`NA_character_` tillbaka med en varning som visar vad som hände, i stället
för ett okontrollerat stopp. De riktade fixarna i tidigare releaser
(ConvertTo-Json, `perl = TRUE`, `\p{L}`) står kvar - det här är ett sista,
heltäckande säkerhetsnät ovanpå dem.



## Fix: `anv_fornamn_efternamn_hamta()` - hittade den riktiga roten till `"input string 1 is invalid UTF-8"`

Samma felmeddelande som i 0.0.0.9009 (`sub(re, "", x, perl = TRUE)` i
`trimws()`) kom tillbaka även efter att 0.0.0.9011 (`ConvertTo-Json`,
bekräftat CLM-säkert och korrekt avkodat med `jsonlite::fromJSON()`)
garanterat gav en giltig UTF-8-sträng tillbaka från PowerShell. Det
visade att felet aldrig satt i PowerShell-anropet eller teckenkodningen
på vägen dit - det satt i R-kodens egen städpipeline.

Rotorsaken: `sub("[^a-zA-ZåäöÅÄÖ ].*", ...)`
använde standardregex-motorn (TRE), vars tolkning av en UTF-8-märkt
sträng beror på R-sessionens **aktiva lokal** - och R på Windows kör som
standard i en icke-UTF-8-lokal (t.ex. svensk `cp1252`), till skillnad
från de flesta Linux/Mac-sessioner. Verifierat här genom att köra samma
kod under en icke-UTF-8-lokal (`LC_ALL=C`): TRE kraschade direkt på en
helt giltig UTF-8-sträng (`"unable to translate ... to a wide string"`) -
och i mindre tydliga fall kan den producera en sträng som ser ut att gå
igenom men faktiskt blivit trasig, vilket är precis vad som kraschade i
`trimws()` ett steg senare på användarens dator.

Löst genom att använda `perl = TRUE` (PCRE) genomgående i hela
städpipelinen, som alltid tolkar en UTF-8-märkt sträng som UTF-8 oavsett
systemlokal. `\p{L}` (vilken Unicode-bokstav som helst) ersätter samtidigt
den hårdkodade å/ä/ö-listan - fungerar nu för namn med vilka bokstäver
som helst, inte bara svenska. Testsviten kördes grönt både under en
UTF-8-lokal och under `LC_ALL=C` för att bekräfta fixen.



## Fix: `anv_fornamn_efternamn_hamta()` - `[Convert]::ToBase64String()` blockeras av Constrained Language Mode

0.0.0.9010:s felmeddelande-ytning (ny i den versionen) avslöjade den
riktiga orsaken till `status 1`: PowerShell på användarens dator kör i
**Constrained Language Mode** - en säkerhetspolicy som är vanlig på hårt
styrda företags-/regiondatorer (t.ex. via WDAC/AppLocker). I det läget är
direkta anrop på godtyckliga .NET-typer som `[Convert]::ToBase64String()`
och `[System.Text.Encoding]::UTF8.GetBytes()` blockerade
(`"Method invocation is supported only on core types in this language
mode"`), medan `Get-CimInstance`/`Select-Object` fungerade fint - de är
cmdlets, inte `[Typ]::Metod()`-anrop.

Base64-omvägen (0.0.0.9009) byts nu ut mot `ConvertTo-Json` - också en
cmdlet, så den fungerar i Constrained Language Mode. Den löser
ursprungsproblemet på köpet: `ConvertTo-Json` escapar icke-ASCII-tecken
som `\uXXXX` som standard, så utdatan är ren ASCII och kan fortfarande
inte förvanskas av någon kodsida. `jsonlite::fromJSON()` (samma paket som
redan användes för Base64-avkodningen) läser tillbaka den i R.

Den interna, testbara hjälpfunktionen döptes om till
`intern_namn_fran_json()` och testerna uppdaterades till det nya formatet.



## Fix: `anv_fornamn_efternamn_hamta()` gav `status 1` på riktig Windows-dator (0.0.0.9009 löste fel orsak)

0.0.0.9009 löste ett riktigt UTF-8-krasch-problem (och den fixen behövs
fortfarande), men en användare testade på sin egen dator direkt efteråt
och fick ett ANNAT fel: `Get-CimInstance`-anropet självt avslutades med
`status 1` (PowerShell-kommandot kraschade innan det ens hann skriva ut
något). Exakt varför `Get-CimInstance ... -Filter "Name=... AND
Domain=..."` kastar ett fel på just den datorn (behörigheter, CIM-tjänst,
nätverk till domänkontrollant - går inte att veta utan att kunna köra
PowerShell själv här) spelar numera mindre roll:

- Hela CIM-delen körs nu i ett `try { ... } catch { $n = $null }` i
  PowerShell-skriptet, i stället för `-ErrorAction SilentlyContinue` per
  cmdlet (som bara dämpar icke-avbrytande fel, inte alla feltyper). Ett
  fel ger nu bara ett tomt namn (→ `NA_character_` i R), aldrig en
  krasch av hela kommandot.
- Provar först `Name` + `Domain` (snabbare), och faller tillbaka till bara
  `Name` om det första försöket inte gav något.
- `system2()` fångar nu även stderr och kommandots exit-status. Misslyckas
  PowerShell-anropet ändå (t.ex. om PowerShell inte går att starta alls)
  visas en varning med den riktiga feltexten i stället för tyst `NA`, så
  nästa fel (om det finns ett) går att diagnostisera utan gissningar.



## Fix: `anv_fornamn_efternamn_hamta()` kraschade fortfarande på riktig Windows-dator (0.0.0.9008 räckte inte)

0.0.0.9008 satte `[Console]::OutputEncoding = UTF8` i PowerShell-skriptet
för att få rätt bytes tillbaka, men det testades aldrig på en riktig
Windows-dator - och räckte inte: `system2(stdout = TRUE)` läser PowerShells
pipe via Windows egen kodsida (t.ex. CP1252), inte de bytes PowerShell
faktiskt skrev. Å/ä/ö blev fortfarande ogiltig UTF-8, som nu kraschade i
`trimws()`/`sub()` med `"input string 1 is invalid UTF-8"` istället för i
den gamla byte-tabellen.

Löst genom att låta PowerShell Base64-koda `FullName` (`[Convert]::ToBase64String`
på UTF-8-bytes) innan det skrivs ut, och avkoda Base64 + UTF-8 i R
(`jsonlite::base64_dec()`, redan ett transitivt beroende via `gh`). Base64
är ren ASCII och kan inte förvanskas av någon kodsida någonstans i kedjan -
eliminerar hela den här felklassen i stället för att lappa den. Lade också
till en `validUTF8()`-koll som extra säkerhetsnät: om avkodningen någonsin
ger ogiltig UTF-8 (t.ex. trasig indata) returneras `NA_character_` i
stället för att krascha.

Avkodnings-/städlogiken bröts ut till en intern, testbar funktion
(`intern_namn_fran_base64()`) och fick egna tester - själva PowerShell-
anropet går fortfarande bara att testa på Windows, men logiken som
faktiskt orsakade kraschen gör det nu på alla OS.



## Fix: `anv_fornamn_efternamn_hamta()` kunde ge fel/krascha på vissa Windows-datorer

Felet rapporterades i en annan session och hade flera orsaker:

- Byte-till-tecken-listan för att rätta till WMI:s teckenkodning
  (`\x94`, `\x93` m.fl.) var felaktig - matchade ingen riktig kodsida (CP850
  har t.ex. Ö på `\x99`, inte `\x93`), och på R 4.2+/Windows (som kör UTF-8)
  är de ensamma bytena inte ens giltig UTF-8, så `gsub()` kunde underkänna
  mönstret helt.
- `Get-WmiObject` är borttaget i PowerShell 7+ (ersatt av `Get-CimInstance`).
- Kommandosträngen byggdes med manuellt eskapade citattecken
  (`\\\"`) i stället för `system2()` + `shQuote(type = "cmd")`.
- `Win32_UserAccount` filtrerades bara på `Name`, vilket kan bli mycket
  långsamt på domänanslutna datorer (räknar upp domänkonton). Filtreras nu
  även på `Domain`.
- Å, ä och ö skrevs ut som vanliga tecken i källkoden (regex och
  varningstext) i stället för `\u`-escapes, vilket ger en WARNING vid
  `R CMD check` och kan förvanskas beroende på hur paketet byggs.

Löst genom att låta PowerShell sätta `[Console]::OutputEncoding` till UTF-8
själv och skriva ut `FullName` direkt - då behövs ingen efterhandsrättning
av enskilda bytes alls.



## fluidPage() i shinyapp-mallens ui.R sätter nu title så webbläsarfliken får rätt text

Ändring som innebär att webbläsarfliken visar rätt titel när man kör en shinyapp skapad med
rddeploy.

---
=======
# rddeploy 0.0.0.9006

## Shinyapp-mallen laddar `rdshinyappar` via `library()` i stället för `source()`

`global.R`-mallen hämtade tidigare `skapa_telemetry()` genom att
`source()`a `func_shinyappar.R` direkt från GitHub (`raw.githubusercontent.com`)
vid varje appstart - ett nätverksberoende vid körning, och paketet
`rdshinyappar` (som redan används av `telemetri_ui()`/`telemetri_server()`
i mallens `ui.R`/`server.R`) har länge haft samma funktion. Nya
Shiny-app-projekt får nu `library(rdshinyappar)` i `global.R` i stället.

# rddeploy 0.0.0.9005

## `.Rproj`-filen som saknades i nya Shiny-app-projekt är tillbaka

`shinyapp_skapa_med_github_repo()` och
`shinyapp_skapa_med_github_repo_forka_befintligt()` skapade ingen
`.Rproj`-fil, trots att det var tanken. Anropet till
`usethis::create_project()` föll bort när funktionerna refaktorerades från
den ursprungliga koden i `Region-Dalarna/funktioner` (`func_API.R`) till
`rddeploy`s stegfunktioner. Ny intern `intern_scaffold_rproj()` anropas nu
tidigt i båda flödena och skapar `.Rproj`-filen (`rstudio = TRUE` sätts
explicit, så den skapas oavsett om man kör från RStudio eller ej).

# rddeploy 0.0.0.9004

## Fixar krasch vid kloning när `grundsokvag` slutar med `/`

`github_lagg_till_repo_fran_github()` och
`webbsida_med_portal_skapa_med_github_repo()` byggde mål-sökvägen till
`gert::git_clone()` med `file.path(grundsokvag, repo_namn)`. Eftersom
`intern_gh_mapp()`/`intern_gh_mapp_an()` alltid lägger till ett avslutande
`/` gav det ett dubbelt snedstreck (`.../gh//repo`), vilket fick
`git_clone()` att krascha med det kryptiska felet
`Error in libgit2::git_clone : invalid argument: 'repo'`. Strippar nu bort
ev. avslutande snedstreck innan `file.path()` byggs, samma mönster som
redan användes i `shinyapp_config.R`.

# rddeploy 0.0.0.9003

## `github_commit_push()` visar åter vilka filer som ändrats

`github_commit_push()`/`github_commit_push_analytikernatverket()` skrev bara
ut fillistan (nya/ändrade/borttagna) när `commit_txt = NULL`, eftersom den
byggdes som en del av det auto-genererade commit-meddelandet. Angav man ett
eget `commit_txt` syntes den inte alls. Skriver nu alltid ut fillistan innan
commit/push, oavsett `commit_txt`.

## Döljer keyrings ofarliga backend-varning

`rddeploy_pat()`s reservväg via keyring (och `intern_foraldrade_keyring_services()`)
kunde skriva ut `"Selecting 'env' backend. Secrets are stored in environment
variables"` från `keyring` självt - ofarligt, bara keyrings engångsval av
lagringsbackend i miljöer utan ett riktigt OS-backend (Linux utan
secret_service, huvudlösa sessioner). Döljs nu specifikt, andra varningar
från keyring syns fortfarande.

---

# rddeploy 0.0.0.9002

## Tydligare urklippshantering

* `github_lista_repo_filer()`/`gh_dia()`/`gh_ppt()`/`ppt_lista_rader()` m.fl.
  kopierade tidigare tyst till urklipp - misslyckades kopieringen (t.ex.
  Linux utan `xclip`/`xsel`/`wl-copy`, eller en huvudlös session utan
  skrivbordsmiljö) hände ingenting alls, utan minsta antydan om varför.
  Ny intern `intern_kopiera_urklipp()` ger nu alltid besked: `"Kopierat
  till urklipp."` när det gick, annars en tydlig förklaring och en
  påminnelse om att kopiera raden/raderna för hand. Samma kod, samma
  `clipr`-paket, oavsett OS - skillnaden är bara att felet syns.

---

# rddeploy 0.0.0.9001

## `rddeploy_auth_check()` utökad

* Flaggar föråldrade keyring-poster `"github"` (användarnamn+lösenord -
  GitHub har inte stött det för git-operationer sedan 2021) och `"git2r"`
  (gav bara git-identitet, ersatt av `git_kontrollera_id_uppgifter()`).
  Rör dem inte automatiskt - bara en varning med kommando för att radera.
* Skriver ut en sammanfattande rad: allt konfigurerat eller något saknas.
* Databas-/keyring-autentisering (`databas_adm`, `rd_geodata`, `.Renviron`)
  ligger medvetet utanför den här funktionen - se
  `rdpostgres::rdpostgres_auth_check()`.

---

# rddeploy 0.0.0.9000

Första versionen. Utbrutet ur `func_API.R` och
`func_landningssida_adminportal.R` i `Region-Dalarna/funktioner`.
Git- och GitHub-anropen är omskrivna att gå via **gert**, **gh** och
**gitcreds** i stället för handrullade `system("git ...")`- och
`git2r`-anrop.

## Konfiguration

* Alla personberoende sökvägar och organisationsnamn läses via
  `getOption("rddeploy.*")` – se `?"rddeploy-config"`.
* `rddeploy_config_status()` visar aktuella värden och om sökvägarna finns.

## Autentisering

* `rddeploy_pat()` – hämtar GitHub-token (GITHUB_PAT → gitcreds → keyring)
  och sätter `GITHUB_PAT` så att gh/gert/credentials hittar den. Ersätter
  `.gh_pat()`.
* `rddeploy_auth_check()` – kort diagnostik (token, konto, scopes,
  git-identitet), i `usethis::git_sitrep()`-anda.
* `git_kontrollera_id_uppgifter()` – sätter lokal git-identitet från den
  globala configen via gert; tar nu emot `repo`.

## Användaruppgifter

* `anv_anvandarkonto_hamta()`, `anv_fornamn_efternamn_hamta()` (Windows;
  returnerar `NA` på annat OS), `anv_epostadress_hamta()` (via `gh`,
  konfigurerbar domän), `anv_hamta_namn_epost_fran_lista()` (personlistan
  konfigurerbar via `options(rddeploy.namn_epost_lista=)`).

## GitHub

* `github_lista_repos()` (+ `_analytikernatverket`) – via `gh`, med
  paginering; returnerar tibble med `privat`/`arkiverad`.
* `github_lista_repo_filer()` (+ `_analytikernatverket`) – hämtar hela
  filträdet i ett anrop (git trees-API). Flaggorna `url_vekt_enbart`/
  `skriv_source_konsol`/`icke_source_repo`/`skriv_ppt_lista` ersatta av
  `retur = c("source", "url", "df", "ppt")`. Sök-DSL:en (OR/`&`/`!`)
  bevarad, utbruten till `intern_filtrera_filnamn()`.
* `gh_dia()`, `gh_ppt()`, `gh_hamta_analytikernatverket()`,
  `ppt_lista_rader()` – urklipp via `clipr`.
* `github_status_filer_lokalt_repo()`, `github_commit_push()`,
  `github_pull_lokalt_repo_fran_github()` (+ `_analytikernatverket`) – via
  `gert::git_status/git_add/git_commit/git_pull` + `intern_gh_push()`.
  HOME/USERPROFILE-dansen borttagen (behövs inte med libgit2).
* `github_lagg_till_repo_fran_github()` (+ `_analytikernatverket`) – via
  `gert::git_clone`; 404-koll via `gh`; `.Rproj` via `usethis` (Suggests).

## Depot

* `depot_hamta_fran()`, `depot_hamta_mapp_fran()`, `depot_skriv_mall_fran()`
  – textfiler via Contents-API med raw-accept (förbi CDN-cache), binärfiler
  via `download_url`.

## GitHub Actions

* `intern_trigga_workflow()`, `intern_vanta_pa_workflow()`,
  `intern_ge_team_behorighet()` – via `gh` (ersätter handrullade
  `httr::POST/PUT` mot Actions- och teams-API:t).

## Webbrapport och portal

* `skapa_webbrapport_github()` – ~400 rader inbäddad text/RMarkdown flyttad
  till `inst/templates/webbrapport/`. Det stora, inaktuella exempel-`.Rmd`:t
  ersatt av ett rent skelett som använder `rddiagram`. git/GitHub via
  `gert` + `usethis`.
* `webbrapport_publicera()`, `webbrapport_avpublicera()` – redan `gert`/`gh`,
  städade; avpublicera triggar workflow via `gh`.
* `webbsida_med_portal_skapa_med_github_repo()`, `dokumentation_sida_skapa()`
  – konfigurerbara sökvägar, team-behörighet via delad hjälpare.

## Shiny-appar

* Mallfiler (`deploy.yml`, `avpublicera.yml`, `global.R`, `ui.R`, `server.R`,
  `_dependencies.R`, `app.css`, `README.md`, ...) i
  `inst/templates/shinyapp/` med `<<platshållare>>` (så att GitHub Actions
  `${{ ... }}` står orört).
* `shinyapp_config()` – validerat config-objekt i stället för ~12 argument.
* Monoliterna (`shinyapp_skapa_med_github_repo` ~730 rader,
  `..._forka_befintligt` ~510) uppdelade i stegfunktioner:
  `intern_scaffold_struktur/appfiler/www/workflows/meta/renv`,
  `intern_init_git_och_github`, `intern_preflight` (skriver ut vad som
  skapas, kräver att föräldermappen finns, ber om bekräftelse om inte
  `force = TRUE`). renv-bootstrappen isolerad i `intern_scaffold_renv()`.
* `shinyapp_publicera()` – `gert` i stället för `system2("git")`; pushar
  default-branchens topp till `publicera-<target>` (som `webbrapport_publicera`).
  `tvinga_omdeploy` för omdeploy av samma commit.
* `shinyapp_avpublicera()`, `shinyapp_flytta()` – `gh`-triggade workflows,
  server-URL:er konfigurerbara (`rddeploy.shiny_host_*`).
* `.gh_pat`/`.gh_push` -> `rddeploy_pat()` / `intern_gh_push()`.

## Utanför rddeploy

* Landningssidefunktionerna (`landningssida_*`) och `kor_cron_jobb()` ligger
  i det egna paketet **`rdadminportal`** (adminportal + serverdrift), skilt
  från rddeploy som är analytikernas arbetsflöden.
* `skapa_hamta_data_skript_pxweb()` - ska inte portas
  (`pxweb2r::pxweb2_data_script_template()` täcker behovet).
