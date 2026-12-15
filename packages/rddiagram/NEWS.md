# rddiagram 0.0.0.9048

* `SkapaStapelDiagram(dataetiketter = TRUE)`, liggande diagram: etiketterna ligger nu vid stapelns ände, till höger om positiva och till vänster om negativa staplar (hjust i det vridna diagrammet). Tidigare förskjöts etiketten ett datavärde i y-led, vilket gav fel avstånd beroende på axelns skala, och vjust lade den ovanför/under stapeln i stället för bredvid.
* Med `dataetiketter = TRUE` får y-axeln lite luft i båda ändar och etiketter utanför axelns gräns behålls. Tidigare togs etiketter vid de största staplarna bort med varningen "Removed rows containing missing values (`geom_text()`)", och etiketten för en stapel som nådde axelns gräns hamnade utanför.
* Liggande diagram utan värdesortering gav 16 varningar ("argument is not numeric or logical: returning NA") av ett `reorder()` på kategorinamnen. Kategorierna behåller nu sin nivåordning utan varning (samma ordning som förut; `vand_sortering = TRUE` vänder den).
* Nya tester för dataetiketter och kategoriordning.

# rddiagram 0.0.0.9047

* `SkapaStapelDiagram()`: staplade diagram med både positiva och negativa värden och facet (`facet_scale = "fixed"`) beräknade y-axelns gräns över alla paneler ihop (staplarna i olika paneler summerades). Gränsen räknas nu per panel och x-värde.

# rddiagram 0.0.0.9046

* `SkapaStapelDiagram()` och `SkapaLinjeDiagram()` lägger filinställningarna (mapp, filnamn, mått, logga, format) som attributet `skrivinfo` på det returnerade diagrammet. Ny funktion `skriv_diagram_fran_skrivinfo()` skriver ett sådant diagram till fil utan att det byggs om.

# rddiagram 0.0.0.9045

* `diagramfarger("utb_floden")`: nya färger ur grafiska profilen (grönt för inflöden, blått för utflöden, tre toner vardera) i stället för Office-grönt och orangebrunt.

# rddiagram 0.0.0.9044

* `SkapaStapelDiagram()`: en namngiven färgvektor (`skickad_namngiven_fargvektor` + `farg_variabler`) tillsammans med `facet_grp` sorterade tidigare om x-axeln inom varje panel efter värdet (`tidytext::reorder_within()`), vilket gav dubbla och felplacerade x-kategorier och ignorerade x-variabelns faktornivåer. Nu görs den omsorteringen bara när `facet_sort = TRUE`.

# rddiagram 0.0.0.9043

* Ny färgskala `diagramfarger("rd_kraftfaltskarta")`: namngivna färger för kraftfältskartan (centrum, solitar, satellit,
  falt, sekundart_falt, lansgrans, och kantfärger).

# rddiagram 0.0.0.9042

* `diagramfarger("rd_bakgrundskarta")`: ljusare textfärger.

# rddiagram 0.0.0.9041

* `diagramfarger("rd_bakgrundskarta")`: gråare färger.

# rddiagram 0.0.0.9040

* Ny färgskala `diagramfarger("rd_bakgrundskarta")`: namngivna färger (land, vatten, skog, bebyggelse, vag, vag_kant,
  jarnvag, ortnamn, vattennamn) för en diskret grå bakgrundskarta.

# rddiagram 0.0.0.9039

* `SkapaStapelDiagram()`: ny parameter `stapel_overlapp` (standard `FALSE`) som lägger
  grupperna ovanpå varandra med genomskinliga staplar i stället för bredvid varandra, och
  `stapel_alpha` (standard 0.6) för genomskinligheten. Passar två grupper som jämförs, t.ex.
  samma mått två olika år: det som skiljer syns som den del av stapeln som sticker ut.
  Går inte ihop med `geom_position_stack`.

# rddiagram 0.0.0.9038

* `skriv_leaflet_till_fil()` (png via webbläsaren): efter att bilden kopierats till
  målmappen kontrolleras att målfilen faktiskt uppdaterats; annars visas ett
  meddelande med filens storlek och ändringstid, och ett fel om kopieringen
  misslyckas (tidigare kunde meddelandet "Karta skapad" visas utan att filen
  ändrats).

# rddiagram 0.0.0.9037

* `skriv_leaflet_till_fil()` (png utan webshot2): webbläsaren provas med flera
  flaggsatser för WebGL (nyare Chrome/Edge kräver `--enable-unsafe-swiftshader`
  för programvaru-WebGL i headless-läge) och den bild som ser ut att ha
  bakgrundskarta behålls. Webbläsarens eventuella felutskrift visas om ingen
  bild skapades. Chrome slås upp tyst (inget "Google Chrome was not found"
  när Edge används).

# rddiagram 0.0.0.9036

* `skriv_leaflet_till_fil()` (png utan webshot2): Edge provas före Chrome, och
  webbläsaren startas utan `--disable-gpu` men med programvaru-WebGL
  (`--enable-unsafe-swiftshader`), så att bakgrundskartan ritas även i nyare Edge
  där WebGL annars saknas i headless-läge. Väntar minst 8 sekunder på kartan.

# rddiagram 0.0.0.9035

* `skriv_leaflet_till_fil()`: standardfaviconen i html-kartor är nu Region Dalarnas
  ikon (256x256 png ur `favicon.ico` i `Region-Dalarna/depot`, ligger i paketet) i
  stället för en neutral kartikon.

# rddiagram 0.0.0.9034

* `skriv_leaflet_till_fil()` med `karta_filformat = "png"`: kan nu ta bilden
  direkt med Chrome/Edge när webshot2 inte går att köra (t.ex. när en
  grupprincip blockerar `processx/supervisor.exe`, "Det här programmet är
  blockerat av en grupprincip"). Ny parameter `zoom` (pixeltäthet, `2` eller
  `3` ger en skarpare bild i samma utsnitt).
* `skriv_leaflet_till_fil()` med html: ny parameter `favicon` (standard `TRUE` =
  en inbyggd kartikon på webbläsarens flik; `FALSE` = ingen; eller sökväg till
  en png/svg/ico) och html-filens titel är nu filnamnet i stället för "leaflet".

# rddiagram 0.0.0.9033

* Nya standardvärden för `lagg_till_bakgrundskarta()`: `landsnamn = FALSE` (landsnamn
  som "Sverige" döljs) och `etikett_opacitet = 0.5` (diskret text). Ange
  `landsnamn = TRUE, etikett_opacitet = 1` för den tidigare texten.

* `lagg_till_bakgrundskarta()`: namnen på kartan visas nu på svenska som standard
  (ny parameter `sprak = "sv"`), t.ex. "Sverige" och "Norge" i stället för
  "Sweden" och "Norway". Där svenskt namn saknas används engelska och därefter
  ortens eget namn. `sprak = "en"` ger engelska namn, `sprak = NULL` stilens
  originaltext. Gäller även kartorna som skapas av rddiagramkatalog.

# rddiagram 0.0.0.9032

* `lagg_till_bakgrundskarta()`: ny parameter `landsnamn`. Med `landsnamn = FALSE`
  döljs landsnamn (t.ex. "Sweden") medan övrig text finns kvar.

# rddiagram 0.0.0.9031

* `lagg_till_bakgrundskarta()`: `etiketter` kan nu också vara `"orter"` (bara
  namn på orter, städer, län och länder - inga vägnamn, vattennamn eller
  flygplatser). Ny parameter `etikett_opacitet` (0-1) tonar ner texten utan att
  ta bort den, t.ex. `etiketter = "orter", etikett_opacitet = 0.5`.

# rddiagram 0.0.0.9030

* `skriv_leaflet_till_fil(karta_filformat = "png")` letar nu efter en
  webbläsare själv: hittar `chromote` ingen Chrome provas Microsoft Edge
  (Chromium-baserad, finns på de flesta Windows-datorer), och sökvägen sätts
  för sessionen. Finns ingen alls stoppas funktionen med ett meddelande om
  vad som behövs, i stället för webshot2:s "Invalid path to Chrome". Egen
  sökväg anges med `Sys.setenv(CHROMOTE_CHROME = "sökväg/till/chrome-eller-msedge")`.

# rddiagram 0.0.0.9029

* `skapa_koropletkarta_ggplot()`: klassgränserna i teckenförklaringen skrivs
  med decimalkomma (t.ex. "-0,5 – 2,0") i stället för decimalpunkt.

# rddiagram 0.0.0.9028

* `skapa_koropletkarta_ggplot()`: `legend_position = "auto"` väljer ett hörn
  inuti kartan där teckenförklaringen inte hamnar ovanpå någon polygon (nere
  till vänster, uppe till höger, nere till höger, uppe till vänster, i den
  ordningen) och placerar den annars till höger om kartan. Legendens storlek
  uppskattas ur textstorlekarna och antalet klasser.

# rddiagram 0.0.0.9027

* `skapa_koropletkarta_ggplot()`: ny parameter `karta_titel_avstand`
  (standard 2, som tidigare) för avståndet mellan titeln och kartan.

# rddiagram 0.0.0.9026

* Ny färgskala `diagramfarger("rd_karta_rod_gron")`: sju ankarfärger från
  profilens röda via vitt till profilens gröna, för kartor och diagram som
  visar minskning och ökning kring noll. Ger en färg per klass när den
  används med `skapa_koropletkarta_ggplot()`.

# rddiagram 0.0.0.9025

* `skapa_koropletkarta_ggplot()`: med klassindelning och flera färger
  knyts nu varje färg till sin klass. Tidigare tilldelades färgerna i
  ordning till de klasser som förekom i data, så att färgerna hamnade fel
  när de lägsta (eller högsta) klasserna saknades, och funktionen
  kraschade med "Insufficient values in manual scale" om fler klasser
  förekom än antalet färger. En färgvektor som är kortare än antalet
  klasser tolkas nu som ankarfärger (t.ex. rött, vitt, grönt) som
  interpoleras till en färg per klass.

# rddiagram 0.0.0.9024

* `skriv_leaflet_till_fil()` skriver nu ett meddelande med filens sökväg
  ("Karta skapad: ..."), som `skapa_koropletkarta_ggplot()` redan gjorde,
  och returnerar sökvägen osynligt.
* Ny parameter `delat_bibliotek`. Med `TRUE` läggs kartans JavaScript i en
  gemensam mapp `lib` bredvid html-filerna i stället för att bäddas in i
  varje fil, så att många kartor i samma mapp blir små filer.

# rddiagram 0.0.0.9023

## Ny funktion: `lagg_till_bakgrundskarta()`

En ljus, neutral bakgrundskarta för leaflet-kartor, i stil med CartoDB
Positron, från [OpenFreeMap](https://openfreemap.org) (OpenStreetMap-data).
Gratis utan API-nyckel och utan begränsning av antalet anrop. Behövs
eftersom CartoDB sedan 25 september 2026 kräver en API-nyckel för sina
rastertiles - utan nyckel visas bara en "API KEY REQUIRED"-bild i stället
för kartan.

OpenFreeMap levererar vektorkartor, så MapLibre GL JS (4.7.1) och
leaflet-pluginet för det (0.0.22) följer med i paketet (`inst/leaflet-maplibre/`,
med licenstexter) och bäddas in i kartan - inget hämtas från ett CDN. Stilarna
`"positron"` (standard), `"bright"` och `"liberty"` finns, och
`etiketter = FALSE` ger en karta helt utan text.

`skriv_leaflet_till_fil()` får `karta_fordrojning` (standard 4 sekunder) för
png-export, så att bakgrundskartan hinner ritas innan bilden tas.

# rddiagram 0.0.0.9022

## Ny funktion: `skriv_leaflet_till_fil()`

Motsvarigheten till `skriv_till_diagramfil()` för leaflet-/htmlwidget-objekt.
`karta_filformat = "html"` (standard) sparar en interaktiv fil - en portabel
enfilsversion om pandoc är installerat, annars en html-fil med en
medföljande `_files`-mapp (faller tillbaka automatiskt i stället för att
krascha). `karta_filformat = "png"` sparar en statisk ögonblicksbild via
paketet webshot2 (kräver det paketet samt en lokalt installerad
Chrome/Chromium). Används av de nya `karta_*()`-funktionerna i
rddiagramkatalog.

# rddiagram 0.0.0.9020

## Ny parameter: `jamforelse_label` - siffra inne i jämförelsecirkeln

`jamforelse_label = TRUE` skriver ut `jamforelse_varde` som siffra inne i
jämförelsecirkeln, precis som `visa_antal` gör för branschcirklarna.
Textfärgen följer `diskreta_labels` (nyans av `jamforelse_farg` om `TRUE`,
annars vitt/svart efter luminans) och storleken följer `storlek_labels`.
Döljs automatiskt om siffran inte får plats i cirkeln, med samma kontroll
som branschernas siffror (0.0.0.9019). Standard är `FALSE` (oförändrat).

# rddiagram 0.0.0.9019

## `caption_hela_bredden = TRUE` är nu standard

Ändrat default för `caption_hela_bredden` i `skapa_packed_circles()` från
`FALSE` till `TRUE` - `diagram_caption` placeras längst till vänster i
hela bilden som standard. Sätt `caption_hela_bredden = FALSE` för det
gamla beteendet (caption bara i linje med klungans vänstra kant).

## Siffror som inte får plats i sin egen cirkel döljs nu automatiskt

`visa_antal = TRUE` kunde tidigare skriva ut en siffra som var bredare än
cirkeln den stod i - särskilt när grannceller hade olika antal siffror
(t.ex. "150" bredvid "103 046"), så texten stack ut och krockade med
grannens etikett. Varje siffra kontrolleras nu mot sin EGEN cirkels
radie (textbredden räknas från antal tecken, inte bara från den
generella `antal_min`-tröskeln) - får den inte plats skrivs den inte ut.
Ingen ny parameter krävs, detta gäller automatiskt.

## Fix: stora, runda tal i etiketter kunde bli vetenskaplig notation

`format()`-anropen för siffror i cirklarna och vid skalbubblorna saknade
`scientific = FALSE`, så ett runt tal som 100000 kunde skrivas ut som
"1e+05" istället för "100 000". Upptäckt medan testet för ovanstående fix
skrevs.

# rddiagram 0.0.0.9018

## Fix: `caption_hela_bredden = TRUE` krockar inte längre med skalbubblor

`diagram_caption` med `caption_hela_bredden = TRUE` placeras nu under
BÅDE klungan och eventuella skalbubblor (`skal_bubblor`), inte bara under
klungan. Löser krocken som nämndes i NEWS för 0.0.0.9017 - skalbubblorna
staplas vertikalt kring klungans mitt och kan sticka ner lägre än den, så
captionens y-position räknas nu från det lägsta av de två.

# rddiagram 0.0.0.9017

## Ny funktion: `diagram_caption` kan placeras längst till vänster i hela bilden

Ny parameter `caption_hela_bredden` i `skapa_packed_circles()`. Standard
(`FALSE`) är som tidigare - caption i linje med klungans vänstra kant.
Med `caption_hela_bredden = TRUE` placeras den istället vid den faktiska
vänstra panelkanten, dvs. längst till vänster i hela bilden - förbi
eventuella skalbubblor (`skal_bubblor`) till vänster om klungan.

Obs: finns både `skal_bubblor` och `caption_hela_bredden = TRUE` kan
captionen hamna bakom skalbubblorna om den är lång - de delar då samma
vänstra utrymme.

# rddiagram 0.0.0.9016

## Ny funktion: `skapa_packed_circles()` kan lägga på logga direkt

Nya parametrar `logga` (`TRUE` = Region Dalarnas standardlogga, `FALSE` =
ingen, en sökväg/URL = egen logga) och `logga_storlek` (loggans bredd =
bildens bredd delat med detta tal, standard `15`) - samma mönster som
redan finns i `skriv_till_diagramfil()`/`skapa_stapeldiagram()`. `logga`
är `TRUE` som standard, så befintliga anrop med `spara_bildfil = TRUE`
får nu en logga nere i högra hörnet utan att något behöver ändras; sätt
`logga = FALSE` för att slippa den.

# rddiagram 0.0.0.9015

## Justering: jämförelsecirkeln i `skapa_packed_circles()` sitter lite närmare sina grannar

`jamforelse_overlapp` (standard var `0.3`) höjd till `0.45`, efter
feedback mot ett riktigt diagram - cirkeln knuffas nu lite mer in mot
klungan så den sitter lite närmare både den större och den mindre
branschen den rankningsmässigt ligger mellan. Höj (t.ex. `0.6`) eller
sänk (mot `0`) `jamforelse_overlapp` själv för att styra avståndet
ytterligare.

Städade också bort ett par inaktuella "under cirkeln"-kommentarer i
dokumentationen - etiketten ligger sedan 0.0.0.9013 bredvid cirkeln, inte
under.

---

# rddiagram 0.0.0.9014

## Förbättring: jämförelsecirkelns auto-vinkel pekar nu mot de VERKLIGA rankningsgrannarna

Byggde vidare på auto-vinkeln för jämförelsecirkeln i `skapa_packed_circles()`
(se 0.0.0.9013) efter att ha testat mot ett riktigt diagram där cirkeln
hamnade lite för allmänt placerad ovanför klungan i stället för tydligt
mellan sina två storleksgrannar.

`jamforelse_vinkel = NULL` (standard) pekar nu mot mittpunkten mellan de
TVÅ branscher jämförelsecirkeln rankningsmässigt hamnar mellan - branschen
den är näst större än och branschen den är näst mindre än - läst direkt
från den redan färdigpackade, riktiga klungan (inte en separat, kastad
provpackning som bara gav en ungefärlig riktning). Cirkeln hamnar då
tydligt och symmetriskt mellan just de två bubblorna den rankningsmässigt
ligger mellan, lika nära båda. Finns bara en granne (störst/minst av alla)
används dess egen riktning; finns ingen granne alls (en enda bransch)
faller det tillbaka på rakt ner.

---

# rddiagram 0.0.0.9013

## Förbättring: jämförelsecirkelns placering i `skapa_packed_circles()`

Byggde vidare på jämförelsecirkeln (`jamforelse_namn`/`jamforelse_varde`,
se 0.0.0.9012) utifrån att testa mot riktiga diagram:

* `jamforelse_vinkel` är nu `NULL` som standard i stället för fast `-90`
  (rakt ner): riktningen räknas automatiskt ut från var cirkeln NATURLIGT
  skulle hamna om den packades in bland branscherna efter sin storlek - en
  egen, kastad provpackning som inte påverkar de riktiga branschernas
  layout. En jämförelsecirkel som t.ex. är fjärde störst hamnar då
  synligt mellan tredje och fjärde största bransch, i vilken riktning det
  än är. Ange `jamforelse_vinkel` explicit för att styra riktningen
  manuellt som tidigare.
* Etiketten placeras nu SIDLED (höger om cirkeln ligger på klungans högra
  halva, annars vänster) i höjd med cirkelns centrum, i stället för
  rakt under/över/bredvid i cirkelns egen riktning. Enklare att hitta
  öppen yta, och konkurrerar inte längre om utrymmet ovanför klungan där
  titeln ligger - den tidigare varianten kunde krocka med en lång titel
  när cirkeln hamnade högt upp.
* R CMD check-NOTE om `lbl_hjust`/`lbl_x`/`lbl_y` (data masking-kolumner
  som R CMD check inte kände igen) fixad via `globalVariables()`.

---

# rddiagram 0.0.0.9012

## Ny funktion: jämförelsecirkel i `skapa_packed_circles()`

Nya parametrar `jamforelse_namn`/`jamforelse_varde` (+ `jamforelse_farg`,
`jamforelse_alpha`, `jamforelse_vinkel`, `jamforelse_overlapp`,
`jamforelse_textstorlek`, `jamforelse_radbryt`) ritar en extra cirkel
UTANFÖR klungan - t.ex. antalet som varken arbetar eller studerar (IVAS),
för att visa hur den gruppen skulle ranka storleksmässigt mot branscherna
utan att förväxlas med en riktig bransch. Cirkelns storlek använder samma
skala som branschcirklarna (`radie_av_antal()`), den ritas grå och
halvgenomskinlig som standard, och knuffas delvis in mot klungans kant
(`jamforelse_overlapp`, standard 0.3) så den ser ut att höra ihop med
klungan utan att ligga packad bland branscherna. Kräver `grupp_kol = NULL`
(en enda klunga, `layout = "none"`) - stoppar med ett tydligt fel annars.

Panelens mått (`bildmatt`, och den sparade bildfilens storlek) tar nu med
jämförelsecirkeln och dess etikett, så inget klipps. OBS: eftersom
bildbredden normalt beräknas automatiskt utifrån innehållets proportioner
vid en FAST `bildhojd`, kan en jämförelsecirkel - som gör diagrammet högre
- göra den automatiska bredden för smal för en lång `titel`. Höj
`bildbredd` manuellt eller korta titeln om det händer (samma beteende som
för andra ovanligt höga diagram, inte unikt för jämförelsecirkeln).

---

# rddiagram 0.0.0.9011

## Buggfix: `skapa_packed_circles(grupp_kol = ...)` kraschade med "object 'dalarna_layout' not found"

Hände när funktionen anropades som `rddiagram::skapa_packed_circles(...)`
utan ett föregående `library(rddiagram)`. Orsaken är en lite okänd
R-detalj: data i `data/`-mappen (lazydata, som `dalarna_layout`) binds
inte in i paketets namnrymd förrän paketet *attachas* med
`library()`/`require()` - att bara ladda namnrymden (vilket
`paket::funktion()` gör) räcker inte. Det gäller även
`rddiagram:::dalarna_layout` (trippelkolon) - den slår bara upp direkt i
namnrymden utan att trigga datainläsningen, så den ger exakt samma fel.
`rddiagram::dalarna_layout` (dubbelkolon) fungerar däremot alltid, oavsett
om paketet är attachat eller ej, eftersom `::` går via
`getExportedValue()` som hanterar lazydata korrekt. `skapa_packed_circles()`
använder nu den formen internt för sin standard-`layout_tabell`.

---

# rddiagram 0.0.0.9010

## Dokumentation: exempel för `skapa_packed_circles()`

Lade till ett `@examples`-avsnitt som visar att nästan alla parametrar har
vettiga standardvärden och inte behöver sättas - det enklaste anropet
anger bara `data` och `antal_kol`, och lägger man till `grupp_kol` (t.ex.
kommunkolumnen) väljer funktionen automatiskt den geografiska
Dalarna-layouten.

Lade också till `"value"` i `antal_kol_kandidater` (utöver `"varde"` och
`"antal"`), så att en kolumn som heter `value` hittas automatiskt när
`antal_kol` inte anges.

---

# rddiagram 0.0.0.9009

## Buggfix: `fokusera_varden = NA` kraschade i `SkapaStapelDiagram()`

Samma NA-som-NULL-konvention som tidigare `x_var_fokus`/`skickad_x_grupp`/
`x_axis_visa_var_xe_etikett`-fixar missades för `fokusera_varden`: kod
skriven mot original-`func_SkapaDiagram.R` sätter ofta en lista med
annoteringar till `NA` (i stället för `NULL`) när inga annoteringar ska
visas. Det gick vidare oskyddat till annoteringskoden, som kraschade med
"$ operator is invalid for atomic vectors" i stället för att betyda
"inga annoteringar". Hittat vid migrering av
`diag_inr_flyttnetto_inr_utr_fodda_scb.R` i diagram-repot. `NA`
normaliseras nu till `NULL`, precis som för de tidigare parametrarna.

---

# rddiagram 0.0.0.9008

## Buggfix: `SkapaLinjeDiagram()` gav alltid streckade/prickade linjer, oavsett `linjetyp_typvektor`

`linetype` mappas i `aes()` till grupperingsvariabeln så fort en gruppering
används, oavsett `linjetyp_typvektor`. Standardvärdet (`linjetyp_typvektor
= NULL` -> `rep("solid", antal_grupper)`) beräknades, men
`scale_linetype_manual()` applicerades bara om vektorn INTE var "solid"
överallt - i standardfallet (ingen linjetyp angiven) hoppades skalan
alltså över, och ggplot2:s egna automatiska streck-/prickmönster användes
i stället, vilket gör legenden svårläst när många grupper visas.
Hittat vid ett användarönskemål om att ta bort linjetyp helt i
`diag_bef_forandring_per_manad.R` i diagram-repot. `scale_linetype_manual()`
appliceras nu alltid när en gruppering finns, så standardfallet blir
solida linjer för alla grupper (anpassningsbart via `linjetyp_typvektor`
som tidigare).

---

# rddiagram 0.0.0.9007

## Buggfix: `x_var_fokus = NA` kraschade i `SkapaStapelDiagram()`

Samma NA-som-NULL-konvention missades för `x_var_fokus`: koden kollade bara
`is.null(x_var_fokus)` för att avgöra `har_fokus`, men anropande skript
skrivna mot original-`func_SkapaDiagram.R` skickar ofta `NA` (t.ex.
`x_var_fokus = ifelse(..., "fokus", NA)`) för "ingen fokusering". Det gick
vidare till `plot_df[[NA]]`, som kraschade med "Can't extract column with
`x_var_fokus`". Hittat vid migrering av
`diagram_arbetsmarknadsstatus_senastear.R` i diagram-repot. `NA`
normaliseras nu till `NULL`, precis som för `skickad_x_grupp` och
`x_axis_visa_var_xe_etikett`.

---

# rddiagram 0.0.0.9006

## Buggfix: `x_axis_visa_var_xe_etikett = NA` kraschade

Samma NA-som-NULL-konvention som tidigare `skickad_x_grupp`-fixen missades
för `x_axis_visa_var_xe_etikett`: den porterade koden kollade bara
`is.null(...)`, men skript skrivna mot original-`func_SkapaDiagram.R`
(default där var `NA`, inte `NULL`) skickar ofta `NA` för "ingen gallring
av x-etiketter". Det gick vidare till `every_nth(NA, ...)`, som kraschade
på `rep(FALSE, NA - 1)` ("invalid 'times' argument"). `NA` normaliseras nu
till `NULL` i både `SkapaStapelDiagram()` och `SkapaLinjeDiagram()`, precis
som för `skickad_x_grupp`.

---

# rddiagram 0.0.0.9005

## `lagg_till_ckm_notering()`: nytt `fran_ar`

Nytt argument `fran_ar` nämner från och med vilket år CKM-metoden gäller,
t.ex. `lagg_till_ckm_notering(capt, TRUE, fran_ar = 2025)` ger "Uppgifter
fr.o.m. 2025 är skyddade med SCB:s CKM-metod ...". Utan `fran_ar` (eller med
egen `ckm_text`) fungerar det precis som förut.

---

# rddiagram 0.0.0.9004

## Buggfix: en egen `manual_color` ignorerades utan gruppering

`intern_valj_farger()` hoppade över en angiven `manual_color` och använde i
stället den hårdkodade standardfärgen `"#4f6228"` så fort diagrammet inte
hade någon gruppering (t.ex. `SkapaStapelDiagram()` utan `skickad_x_grupp`).
Original-`func_SkapaDiagram.R` kollade `manual_color` separat och FÖRE
`brew_palett`/standardfärgen - den prioriteringen hade tappats bort i
porteringen. `manual_color` vinner nu alltid när den är satt, oavsett antal
grupper.

## Ändrat default: `stodlinjer_avrunda_fem = TRUE`

Var `FALSE` i båda `SkapaStapelDiagram()`/`SkapaLinjeDiagram()`. Sedan
tidigare buggfixar i `nice_breaks()`/`Berakna_varden_stodlinjer()` ger
`avrunda_fem`-metoden konsekvent bra stödlinjer, så den är nu standard i
stället för något man måste slå på själv.

## `lagg_till_ckm_notering()`: notering på egen rad

Lades till med `paste(..., sep = "\n")` i stället för mellanslag, så
CKM-noteringen hamnar på en egen rad under den ordinarie bildtexten.

---

# rddiagram 0.0.0.9003

## Nytt: `lagg_till_ckm_notering()`

SCB (och fler) har infört CKM (röjandekontroll) för nyare årgångar av vissa
tabeller - talen kan då avvika några enstaka individer (1-3) från de
faktiska. `lagg_till_ckm_notering(diagram_capt, har_ckm_data)` lägger till
en kort, enhetlig notering om detta i diagrammets bildtext när
`har_ckm_data = TRUE`, i stället för att varje diagramskript hårdkodar
texten själv.

---

# rddiagram 0.0.0.9002

## Buggfix: `skickad_x_grupp = NA` kraschade

`manual_color`, `x_axis_sort_grp`, `logga_path` m.fl. använder genomgående
`NA` som "inget värde" - men `skickad_x_grupp` följde inte samma konvention:
`har_grupp <- !is.null(skickad_x_grupp)` blev sant även när `NA` skickades
(t.ex. `skickad_x_grupp = ifelse(length(kon) == 1, NA, "kön")`, ett vanligt
mönster i diagramskripten), vilket kraschade på `plot_df[[NA]]`.
`SkapaStapelDiagram()`/`SkapaLinjeDiagram()` normaliserar nu `NA` till
`NULL` innan grupperingen avgörs.

---

# rddiagram 0.0.0.9001

## Parameternamn tillbaka till func_SkapaDiagram.R

Efter önskemål: `SkapaStapelDiagram()` och `SkapaLinjeDiagram()` använder
igen de gamla parameternamnen, så befintliga skript fungerar utan
ändring. De ihopslagna namnen finns kvar som **alias**:

| Primärt namn (som förr) | Alias |
|---|---|
| `manual_color` + `brew_palett` | `farger` |
| `lagg_pa_logga` + `logga_path` | `logga` |
| `logga_scaling` | `logga_storlek` |
| `x_axis_sort_value` + `x_axis_sort_grp` (stapel) | `sortera_x` |

`facet_grp` styr facet direkt (ingen `diagram_facet` – den återinförs inte).
Fortsatt borttaget: filter-mekanismen, `AF_special`, `utan_diagramtitel`
(använd `diagram_titel = NULL`), `skriv_till_excelfil`, `berakna_index` i
stapeldiagram (finns kvar i linje).

---

# rddiagram 0.0.0.9000

## Rättat

* `SkapaStapelDiagram()`: när det inte fanns någon x-grupp (bara en
  stapelgrupp) men `farger` var en vektor med fler än en färg kraschade
  bygget med *"Aesthetics must be either length 1 or the same as the data"*.
  Nu används första färgen i det läget, som i originalet och som
  `SkapaLinjeDiagram()` redan gjorde.
* `stodlinjer_avrunda_fem = TRUE` kraschade (*"missing value where TRUE/FALSE
  needed"* i `nice_breaks()`) när datat bara hade en punkt eller alla värden
  var lika (spann = 0). `nice_breaks()` är omskriven:
  * **1-2-5-10-serien** i stället för 1-2.5-5-10 (inget `2.5`-steg).
  * spann som är 0, `NA`, `Inf` eller negativt ger nu steget `1` i stället
    för att krascha.
  * `Berakna_varden_stodlinjer()` räknar spannet från 0 när axeln tvingas
    börja där, så stödlinjerna blir vettiga även när värdena ligger tätt
    men långt från noll.
  * de tunna stödlinjerna delas nu `/2` när det tjocka steget börjar på 2
    (så `2 → 1`, inte `2 → 0.4`), annars `/5` — alltid ett steg på
    1/2/5 × 10^k.

---

Första versionen. Utbrutet ur `func_SkapaDiagram.R`,
`func_diagramfunktioner.R`, `func_logga_i_diagram.R` och
`func_bubbeldiagram.R` i `Region-Dalarna/funktioner`.

## Diagram

* `SkapaStapelDiagram()`, `SkapaLinjeDiagram()` - städade enligt
  `funktioner/REVIEW-SkapaDiagram.md`:
  * borttaget: filter-mekanismen (`skickad_filter_OR_*`), `berakna_index`
    (Stapel - var dead code), `AF_special`, `utan_diagramtitel`,
    `skriv_till_excelfil` (trasig), `min_och_max_negativa`, `%||%`,
    duplicerad stödlinjeberäkning (Linje), ~30 block bortkommenterad kod.
  * `diagram_facet` + `facet_grp` -> **`facet_grp = NULL`** (satt = på).
  * `lagg_pa_logga` + `logga_path` -> **`logga`** (`TRUE`/`FALSE`/`"sökväg"`).
  * `manual_color` + `brew_palett` -> **`farger`** (`NULL`/hex-vektor/palettnamn).
  * `x_axis_sort_value` + `x_axis_sort_grp` -> **`sortera_x`**
    (`NULL`/`TRUE`/heltal).
  * alla `= NA`-sentineller -> `= NULL`.
  * `etikett_format` använder nu `decimal.mark = ","` i båda (var `"."` i Linje).
  * NSE moderniserad: `.data[[...]]` i stället för `as.name()` + `!!`.
  * ~40 % delad kod utbruten: `intern_forbered_plotdata`, `intern_valj_farger`,
    `intern_rd_diagramtema`, `intern_etikett_format`, `intern_yaxel_grans`,
    `intern_stack_extremvarde`, `intern_sortera_stapel_x`.
  * ~90 parametrar -> ~55; ~580/390 rader -> ~250/210.
* `every_nth()`, `ggsave_retry()`, `save_eps_retry()`, `skriv_till_diagramfil()`.

## Hjälpfunktioner (ur `func_diagramfunktioner.R`)

* `hamta_logga_path()`, `nDigits()`, `avrunda_till_multipel()`,
  `hitta_div_for_jamn_intervall()`, `nice_breaks()`,
  `Berakna_varden_stodlinjer()`, `SkapaProcForandrTvaAr()`, `diagramfarger()`.

## Färg/skala (ur `func_API.R`) och logga

* `skalcirklar_skapa()`, `kontrastfarg_hitta()`, `add_logo()`.

## Karta

* `skapa_koropletkarta_ggplot()` - städad enligt granskningen: döda
  `exists()`-wrappers borttagna (`titel_legend` fanns aldrig), `antal_unika`
  beräknas en gång, `karta_farg_hogst = NA`/`karta_bredd = "auto"` -> `NULL`,
  `returnera_ggobj` borttagen, `glue` borttaget. `sf` m.fl. i `Suggests` med
  `requireNamespace()`-vakt.

## Packed circles (ur `func_bubbeldiagram.R`)

* `skapa_packed_circles()`, `aktivera_font()`, `forhandsvisa()`.
* `dalarna_layout` blev paketdata (`data/dalarna_layout.rda`), dokumenterad.
* `library()`-raderna borttagna; ggplot2/packcircles/ggforce kvalificerade.
* `bestam_omfattning()` (intern) använder nu `rdverktyg::hamtakommuner()` m.fl.
  via `requireNamespace()`-vakt i stället för `exists()`/`get()`.
* Hjälpfunktionerna är interna. Filen var redan i bra skick - porten är i
  huvudsak mekanisk; rendering får verifieras mot riktig branschdata.
