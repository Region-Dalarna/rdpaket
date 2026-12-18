# rdhamtadata 0.0.0.9014

* `hamta_svenskarna_och_internet_internetstiftelsen(ar = ...)` läser nu även **Skolbarnen och internet 2018** (elevålder x kön) och **Eleverna och internet 2014** (diagramunderlag; flera diagram per flik delas upp, `fraga` blir diagrammets rubrik). Tidigare gav de två filerna varningen "känner inte igen uppställningen". Fliken 2.6 i Eleverna 2014 (år nedåt) ingår inte.
* **Lokal cache:** filerna sparas nu som standard i en bestående mapp (`tools::R_user_dir("rdhamtadata", "cache")`, `mapp = NULL`) i stället för en temporär mapp. Vid nästa anrop frågas webbservern med ett litet HEAD-anrop (ETag, senast ändrad, storlek) och filen laddas bara ner om den har ändrats. Ny parameter `kontrollera_uppdatering` (standard `TRUE`; `FALSE` använder alltid den lokala filen) och `ladda_ner_igen = TRUE` tvingar fram ny nedladdning. Mappen har en logg, `_filinfo.rds`, över var och när varje fil hämtades. Filer som lagts i mappen för hand och kopior från Wayback Machine kontrolleras aldrig, och utan nätverk används den lokala filen.
* Nedladdning från Wayback Machine försöker nu upp till tre gånger (503 är vanligt). Filer som ändå inte går att hämta kan laddas ner i webbläsaren och läggas i `mapp`.
* `tools` tillagt i Imports, `rlang::.env` importeras.

# rdhamtadata 0.0.0.9013

* `hamta_betalningsvanor_riksbanken()` och `hamta_bita_scb()`: parametern `tyst` ersatt av `visa_meddelanden` (standard `FALSE`), så att funktionerna som standard inte skriver något i konsolen. Sätt `visa_meddelanden = TRUE` för meddelanden om nedladdning, format och hämtade grupper. Varningar visas som förut. `hamta_svenskarna_och_internet_internetstiftelsen()` skriver inga meddelanden och är oförändrad.

# rdhamtadata 0.0.0.9011

* `hamta_betalningsvanor_riksbanken()` tolkar nu alla filer på Riksbankens sida: 2023 (korstabell med viktade antal och andelar, `format = "C"`) hämtas nu, och glesbygdsunderlaget 2018 ingår som eget `underlag` (ny kolumn; övriga `"ordinarie"`). I 2020 års fil räknades raden "Totalt" (antal svarande) tidigare som ett svarsalternativ med andelen 442; den blir nu `bas`.

# rdhamtadata 0.0.0.9010

* Tre nya funktioner som flyttats hit från lösa skript, alla med källan tydligt angiven i dokumentationen:
  * `hamta_betalningsvanor_riksbanken()`: Riksbankens *Svenska folkets betalningsvanor* (sifferunderlag per år, Excel från riksbank.se) i ett gemensamt långt format. Tolkar 2018, 2020, 2022 och 2025 (se 0.0.0.9011 för 2023).
  * `hamta_bita_scb()`: SCB:s *Befolkningens it-användning* (BITA, LE0108) via `pxweb2r`, tio tabeller (internetanvändning, e-handel, eID, personuppgifter m.m.) i ett långt format.
  * `hamta_svenskarna_och_internet_internetstiftelsen()`: tabellbilagan till Internetstiftelsens *Svenskarna och internet* (Excel) i långt format, med signifikans utläst ur cellfärgerna. Kräver `tidyxl` (ny i Imports).
* Nedladdning och sidläsning använder `httr2` (som redan fanns i Imports) i stället för `httr`.

# rdhamtadata 0.0.0.9009

* Ny `hamta_sysselsatta_lan_ar_scb()`: sysselsatta efter arbetsställets belägenhet (dagbefolkning) per län och riket, årsvis från 2008, som nämnare till t.ex. varsel per 1 000 sysselsatta. Kedjar RAMS (TAB900 för 2008-2018, TAB5837 för 2019; 16+ år) och BAS (TAB3785 från 2020; 15-74 år), så serien har ett litet nivåskifte mellan 2019 och 2020. Sparas under sessionen.

# rdhamtadata 0.0.0.9008

* Ny `hamta_varsel_lan_af()`: antal personer berörda av varsel per län, månad och näringsgren från Arbetsförmedlingens Statistikverktyg (2010 och framåt, uppdaterat löpande). Verktyget saknar API och AF:s Excelfiler uppdaterades bara till mars 2026, så datat hämtas ur verktygets exportfunktion med en webbläsare (`skrapa` + `selenider`, i Suggests) utifrån en sparad länk till urval; en manuellt nedladdad CSV kan anges med `fil`. Riket läggs till som summan av alla län och "Ingen uppgift" (stämmer med AF:s riksserie för 194 av 195 jämförda månader). Kolumnen `sni_version` skiljer SNI 2007 från SNI 2025 (införd januari 2026). `varsel_af_rensa_cache()` tömmer sessionens cache.

# rdhamtadata 0.0.0.9007

* Ny funktion `hamta_konsumtionskompassen_data()` hämtar konsumtionsbaserade utsläpp per capita (riket, län, kommuner) från Konsumtionskompassen (SEI). Sajten saknar API, så datat läses ur sidornas inbäddade data med en parser i R (ingen JavaScript körs). Sidor cachas under sessionen (`konsumtionskompassen_rensa_cache()`). `konsumtionskompassen_viktat_regionvarde()` ger befolkningsviktade värden för egna kommungrupper. Datat är CC BY-NC-ND 4.0: icke-kommersiellt, oförändrat och med källhänvisning.

# rdhamtadata 0.0.0.9006

* `hamta_befprognos_diff_data()`: startårets folkmängd hämtades med åldersgrupps- och totalkoder som bara finns i TAB5557, så för startår i TAB638 saknades 100+ år och totalen (andel blev `Inf`). Totalen räknas nu alltid som summan av åldersraderna och 100+ hämtas med kodnamn för båda tabellerna.

# rdhamtadata 0.0.0.9005

* `hamta_befprognos_data()` använder `rdverktyg::meddela_manuell_datakalla()` för meddelandet om lokala Profet-/Halland-mappar, så att det kan stängas av med `options(rdverktyg.visa_manuell_datakalla = FALSE)`. Meddelandets text är samma som för övriga manuella källor.

# rdhamtadata 0.0.0.9004

* Fixar `hamta_befprognos_data()` mot mappar med Excel-filer från Hallands
  skript (`befprognos_*_ettarsklasser_kon_*.xlsx`): hämtningen kraschade
  med `object '.SD' not found`. Summeringen använde data.table-syntax, men
  paketet importerar inte data.table och då tolkas `[` som en vanlig
  data.frame. Summeringen görs nu med dplyr, och `data.table` är borttaget
  som beroende.
* Prognosår och filtyp (län/kommun) läses nu ur filnamnet i stället för ur
  hela sökvägen. Siffror eller ordet "lan" i mappens namn kunde annars
  ge fel prognosår eller felaktigt bortfiltrerade filer.
* `hamta_befprognos_data()` kraschade med `non-numeric argument to binary
  operator` om `prognos_ar` angavs som text, t.ex. `prognos_ar = "2024"`.
  Nu fungerar det.
* Tester för `hamta_befprognos_data()` mot lokala Profet-csv och Hallands
  xlsx-filer.

# rdhamtadata 0.0.0.9003

* Ny funktion `hamta_pendling_rams_bas_scb()` - pendlingsdata (RAMS/BAS)
  mellan bostads- och arbetsställekommun, från fyra v2-tabeller
  (TAB5850/TAB333/TAB334/TAB1830). Utbrutet ur `Region-Dalarna/hamta_data`,
  som redan var ren pxweb2r (ingen `funktioner`-repot/legacy pxweb-koppling)
  - ingen omskrivning behövdes utöver namespace-porteringen. Används av
  den kommande `karta_pendling_scb()` i rddiagramkatalog.

# rdhamtadata 0.0.0.9002

* `hamta_befprognos_data()` skriver nu ut samma typ av konsolvarning som
  alla `diag_*()`-funktioner i rddiagramkatalog när den faktiskt läser
  Profet-/Halland-filer från en lokal mapp (t.ex. G:) - tidigare visades
  bara ett meddelande när mappen SAKNADES (då byttes den ut mot SCB:s
  API), inte när den fanns och faktiskt användes. Utan meddelandet fanns
  risken att man tror datan är en live SCB-hämtning fast den i
  verkligheten är en manuell ögonblicksbild som inte uppdateras
  automatiskt.

# rdhamtadata 0.0.0.9001

* Ny funktion `hamta_befprognos_riket_inr_utr_scb()` - befolkningsprognos
  för riket uppdelat på ålder, kön och inrikes/utrikes född. Motsvarar
  v1-tabellen BE0401A/BefolkprognRevNb, som källrepot (Region-Dalarna/
  hamta_data) flaggade som "inte migrerad till pxweb2r ännu" och därför
  fortfarande körde via source() mot func_API.R. v2-motsvarigheten
  (TAB5974) hittades och verifierades via `pxweb2r::pxweb2_search_tables()`
  och en live-jämförelse av variabelstruktur/etiketter - ingen
  legacy-pxweb-kod behövde portas.

# rdhamtadata 0.0.0.9000

* Nytt paket. Första innehåll: `hamta_befprognos_data()` och
  `hamta_befprognos_diff_data()`, utbrutna ur
  `Region-Dalarna/hamta_data` (befolkningsprognoser från SCB:s API
  via `pxweb2r`, eller från lokala Profet-/Halland-prognosfiler).
* `hamta_befprognos_diff_data()` migrerades utan den tidigare
  `spara_excelfil`-parametern - den var redan oanvänd i källskriptet
  (ingen `writexl`-export skedde någonstans i funktionskroppen), så
  den och det tillhörande `writexl`-beroendet togs bort i stället för
  att portas som död kod.
