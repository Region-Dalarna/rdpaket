# =============================================================================
# Julspecial - delad julpynts-motor för alla Shiny-appar. Snöfall, ljusslinga
# i sidhuvudet, tomteluva på titeln, en gran med paket i sidfoten, och en
# tomte i pixelgrafik som vandrar/cyklar/kör förbi över skärmen - temat på
# tomten/fordonet väljs per app med `figur`, så varje app får sin egen
# julkaraktär utan att behöva en egen kopia av motorn.
#
# Allt ritas i webbläsaren (CSS och JavaScript i en liten snutt), inga
# bildfiler behövs. Dekorationen ligger ovanpå sidan, fångar inga klick
# (pointer-events: none) och ändrar inte layouten. Den lilla knappen
# "Julspecial" nere till vänster slår av och på den, och valet sparas i
# webbläsaren. Den som har aktiverat "minska rörelse" i sitt system får
# inga animationer.
# =============================================================================

#' Är det jul?
#'
#' Sant 1 december till 6 januari - standardvärdet för `aktiv` i
#' [julspecial()].
#'
#' @param datum Datum att testa. Standard: dagens datum.
#'
#' @return `TRUE`/`FALSE`.
#' @export
jul_period <- function(datum = Sys.Date()) {
  m <- as.integer(format(datum, "%m")); d <- as.integer(format(datum, "%d"))
  m == 12 || (m == 1 && d <= 6)
}

#' Julpynt för en Shiny-app
#'
#' Lägg till snöfall, en blinkande ljusslinga under sidhuvudet, en tomteluva
#' på titeln, en gran med paket i sidfoten, och en tomte (eller ett fordon) i
#' pixelgrafik som vandrar förbi över skärmen - temat på figuren väljs per
#' app så att julpyntet känns anpassat men hela motorn delas.
#'
#' Används så här:
#'   1. I `global.R`: `library(rdshinyappar)`
#'   2. I `ui.R`, inuti `fluidPage(...)`: `julspecial(figur = "...")`
#'
#' Som standard är den på 1 december-6 januari. Tvinga på eller av med
#' `aktiv`, eller låt besökaren själv styra med knappen "Julspecial" i
#' sidans hörn (valet sparas i webbläsaren).
#'
#' @param figur Vilken karaktär som vandrar/kör förbi, eller vilken scen som
#'   spelas upp. En av `"cykel"` (cyklande tomte, som i Cykelpotential),
#'   `"lastbil"`, eller en gående tomte med en rekvisita: `"gang_portfolj"`,
#'   `"gang_ingen"` (bara tomten, ingen rekvisita) - eller en egen liten scen
#'   med ett eget händelseförlopp: `"buss"` (tomte i kollektivtrafiken, en
#'   renskjuts som stannar vid en hållplats), `"bil"` (tomte lokala
#'   ekonomier - säljer nallar i ett stånd), `"raket"` (tomte BRP+ - sätter
#'   fast ett plustecken på raketen och flyger iväg), `"foretag"` (en
#'   julpyntad företagsgata som tänds när tomten går förbi), `"gang_knyte"`
#'   (en stork släpper en nisse i barnvagnen), `"gang_sack"` (mynt studsar ur
#'   en pengasäck), `"gang_lykta"` (en tomtepolis svepande med en ficklampa),
#'   `"gang_bok"` (tomten tar studenten - hoppar och kastar mössan bland
#'   konfetti), `"gang_pepparkakshus"` (ett pepparkakshus tomten går in i och
#'   tittar ut genom fönstret på), eller `"gang_platta"` (tomte digital -
#'   skriver ut ett julkort och går iväg med det).
#' @param ljus_farger Färger (hex) i ljusslingan, som cyklas i tur och
#'   ordning. Variera gärna per app för lite omväxling, t.ex.
#'   `c("#c8102e", "#158daf")` för en polisapp (blinkande rött/blått).
#' @param aktiv Om julpyntet visas alls. Standard: [jul_period()], dvs. på
#'   1 december-6 januari.
#' @param snoflingor Antal snöflingor (0 = inget snöfall).
#' @param ljusslinga Om ljusslingan under sidhuvudet visas.
#' @param gran Om granen med paket i sidfoten visas.
#' @param startar_pa Om julpyntet är på redan vid sidladdning för en
#'   besökare som inte gjort något val än. `FALSE` (standard) låter
#'   besökaren själv slå på det med knappen.
#'
#' @param forhandsgranskning Internt - används av
#'   [sasongspynt_generera_forhandsgranskning()] för att rendera EN
#'   stillbild av figuren till en dedikerad canvas (`id="rd-forhandsgranskning"`)
#'   istället för att starta hela julpyntet. Vanlig kod ska aldrig sätta
#'   den här till `TRUE`.
#'
#' @return UI-taggar (CSS + JavaScript) att lägga in i `fluidPage(...)`.
#' @export
julspecial <- function(figur = "cykel",
                       ljus_farger = c("#c8102e", "#ffd378", "#8edded", "#54b798", "#f8aab6"),
                       aktiv = jul_period(),
                       snoflingor = 70,
                       ljusslinga = TRUE,
                       gran = TRUE,
                       startar_pa = FALSE,
                       forhandsgranskning = FALSE) {
  if (!isTRUE(aktiv)) return(NULL)

  giltiga_figurer <- c("cykel", "buss", "lastbil", "bil", "raket", "foretag",
                       "gang_knyte", "gang_sack", "gang_lykta", "gang_portfolj",
                       "gang_bok", "gang_platta", "gang_pepparkakshus", "gang_ingen")
  figur <- match.arg(figur, giltiga_figurer)

  inst <- sprintf(
    "{figur: %s, snoflingor: %d, ljusslinga: %s, gran: %s, startarPa: %s, ljusFarger: %s, forhandsgranskning: %s}",
    jsonlite::toJSON(figur, auto_unbox = TRUE), as.integer(snoflingor), tolower(isTRUE(ljusslinga)),
    tolower(isTRUE(gran)), tolower(isTRUE(startar_pa)), jsonlite::toJSON(ljus_farger),
    tolower(isTRUE(forhandsgranskning))
  )

  css <- "
    #jul-knapp { position: fixed; left: 12px; bottom: 12px; z-index: 10001; padding: 4px 12px; font-size: 12px;
      font-family: inherit; border: 2px solid #424242; border-radius: 0; background: #fff; color: #424242;
      cursor: pointer; box-shadow: 3px 3px 0 #424242; line-height: 1.4; }
    #jul-knapp:hover { background: #ffec9f; }
    #jul-knapp:focus-visible { outline: 3px solid #158daf; outline-offset: 2px; }
    /* Allt annat visas bara när julen är på */
    #jul-sno, .jul-tomte, .jul-ljus, .jul-gran, .jul-luva { display: none; }
    body.jul-pa #jul-sno { display: block; }
    body.jul-pa .jul-tomte { display: block; }
    body.jul-pa .jul-ljus, body.jul-pa .jul-gran { display: block; }
    body.jul-pa .jul-luva { display: inline-block; }
    #jul-sno { position: fixed; inset: 0; width: 100%; height: 100%; pointer-events: none; z-index: 10000; }
    .jul-tomte { position: fixed; bottom: 0; left: 0; z-index: 10000; pointer-events: none; }
    .jul-tomte-i { position: relative; image-rendering: pixelated; background-repeat: no-repeat; transform-origin: 50% 100%; }
    .jul-huvud { position: absolute; image-rendering: pixelated; background-repeat: no-repeat; }
    .jul-ljus { position: absolute; left: 0; right: 0; bottom: -9px; height: 10px; pointer-events: none; z-index: 2; }
    .jul-ljus i { position: absolute; top: 0; width: 6px; height: 8px;
      border-radius: 50% 50% 50% 50% / 30% 30% 70% 70%; animation: jul-blink 1.6s ease-in-out infinite; }
    .jul-ljus::before { content: ''; position: absolute; left: 0; right: 0; top: 0; height: 2px; background: #2f4f2f; opacity: .55; }
    @keyframes jul-blink { 0%, 100% { opacity: 1; } 50% { opacity: .3; } }
    .jul-gran { position: absolute; right: 56px; bottom: 100%; pointer-events: none; image-rendering: pixelated; background-repeat: no-repeat; }
    .jul-luva { vertical-align: middle; margin-right: 10px; image-rendering: pixelated; background-repeat: no-repeat; }
    #jul-notis { position: fixed; left: 12px; bottom: 58px; z-index: 10002; max-width: 270px; padding: 10px 28px 10px 12px;
      background: #fff5cc; color: #424242; border: 2px solid #424242; box-shadow: 3px 3px 0 #424242;
      font-size: 13px; line-height: 1.45; opacity: 0; transition: opacity .5s; pointer-events: none; }
    #jul-notis.jul-syns { opacity: 1; pointer-events: auto; }
    #jul-notis b { color: #c8102e; }
    #jul-notis button { position: absolute; top: 2px; right: 4px; border: 0; background: transparent; font-size: 18px;
      line-height: 1; cursor: pointer; color: #424242; padding: 2px 4px; }
    #jul-notis::after { content: ''; position: absolute; left: 24px; bottom: -10px; width: 0; height: 0;
      border-left: 8px solid transparent; border-right: 8px solid transparent; border-top: 8px solid #424242; }
    @media (prefers-reduced-motion: reduce) {
      #jul-notis { transition: none; }
      .jul-tomte { left: 24px; }
      .jul-ljus i { animation: none; }
    }
  "

  js <- paste0("
(function () {
  var INST = ", inst, ";
  var NYCKEL = 'jul_special_av';
  function lasa() { try { return localStorage.getItem(NYCKEL); } catch (e) { return null; } }
  function spara(v) { try { localStorage.setItem(NYCKEL, v); } catch (e) {} }
  var minskaRorelse = window.matchMedia && window.matchMedia('(prefers-reduced-motion: reduce)').matches;

  // ---- Pixelgrafik: ritas från textrader, en bokstav per pixel -------------------------------
  var PAL = { R: '#c8102e', W: '#ffffff', S: '#f1c9a5', K: '#2b2b2b', B: '#5a3a1e', G: '#2e7d32', L: '#1b5e20',
              Y: '#ffd378', O: '#e2a855', H: '#8edded', D: '#158daf', P: '#f8aab6', N: '#424242',
              M: '#a0693a', C: '#f1d9b5', A: '#d9b777', F: '#aab4bb', Q: '#8c1a2b', U: '#3a2812', J: '#f3b94d' };
  function rita(rader, skala, kontur) {
    var pad = kontur ? 1 : 0, br = rader[0].length + 2 * pad, hj = rader.length + 2 * pad;
    var c = document.createElement('canvas'); c.width = br * skala; c.height = hj * skala;
    var x = c.getContext('2d');
    function fylld(r, i) { return r >= 0 && r < rader.length && i >= 0 && i < rader[r].length && !!PAL[rader[r].charAt(i)]; }
    if (kontur) {
      x.fillStyle = '#424242';
      for (var r = -1; r <= rader.length; r++) for (var i = -1; i <= rader[0].length; i++) {
        if (!fylld(r, i) && (fylld(r - 1, i) || fylld(r + 1, i) || fylld(r, i - 1) || fylld(r, i + 1)))
          x.fillRect((i + pad) * skala, (r + pad) * skala, skala, skala);
      }
    }
    for (var y = 0; y < rader.length; y++) for (var j = 0; j < rader[y].length; j++) {
      var t = rader[y].charAt(j); if (PAL[t]) { x.fillStyle = PAL[t]; x.fillRect((j + pad) * skala, (y + pad) * skala, skala, skala); }
    }
    return c;
  }
  function nyttRutnat(BR, HJ) { var g = []; for (var y = 0; y < HJ; y++) { var r = []; for (var x = 0; x < BR; x++) r.push('.'); g.push(r); } return g; }
  function sattPx(g, x, y, c, BR, HJ) { x = Math.round(x); y = Math.round(y); if (x >= 0 && x < BR && y >= 0 && y < HJ) g[y][x] = c; }
  // tjock: 0 = en pixel bred linje, 1 = lägg även till pixeln till höger, 2 = lägg även till pixeln under
  function dragLinje(g, x0, y0, x1, y1, c, tjock, BR, HJ) {
    x0 = Math.round(x0); y0 = Math.round(y0); x1 = Math.round(x1); y1 = Math.round(y1);
    var dx = Math.abs(x1 - x0), dy = -Math.abs(y1 - y0), sx = x0 < x1 ? 1 : -1, sy = y0 < y1 ? 1 : -1, fel = dx + dy;
    for (var n = 0; n < 200; n++) {
      sattPx(g, x0, y0, c, BR, HJ);
      if (tjock === 1) sattPx(g, x0 + 1, y0, c, BR, HJ);
      if (tjock === 2) sattPx(g, x0, y0 + 1, c, BR, HJ);
      if (x0 === x1 && y0 === y1) break;
      var e2 = 2 * fel;
      if (e2 >= dy) { fel += dy; x0 += sx; }
      if (e2 <= dx) { fel += dx; y0 += sy; }
    }
  }
  function fyllRad(g, y, x0, x1, c, BR, HJ) { for (var x = x0; x <= x1; x++) sattPx(g, x, y, c, BR, HJ); }
  function stampla(g, rader, ox, oy, BR, HJ) {
    for (var y = 0; y < rader.length; y++) for (var x = 0; x < rader[y].length; x++) {
      var t = rader[y].charAt(x); if (t !== '.') sattPx(g, ox + x, oy + y, t, BR, HJ);
    }
  }
  function ritaHjul(g, cx, cy, grader, r, BR, HJ) {
    for (var dy = -r - 1; dy <= r + 1; dy++) for (var dx = -r - 1; dx <= r + 1; dx++) {
      var d = Math.sqrt(dx * dx + dy * dy);
      if (d >= r - 0.6 && d < r + 0.5) sattPx(g, cx + dx, cy + dy, 'N', BR, HJ);
    }
    for (var k = 0; k < 4; k++) {
      var v = (grader + k * 45) * Math.PI / 180, ex = Math.cos(v) * (r - 1), ey = Math.sin(v) * (r - 1);
      dragLinje(g, cx - ex, cy - ey, cx + ex, cy + ey, 'F', 0, BR, HJ);
    }
    sattPx(g, cx, cy, 'N', BR, HJ);
  }
  // Tvåledsbenet (lår + underben): räknar ut knäet så foten når målpunkten, knät böjer framåt.
  function ritaBen(g, hoft, fot, byxa, stovel, BR, HJ) {
    var L1 = 6.5, L2 = 7, dx = fot[0] - hoft[0], dy = fot[1] - hoft[1], d = Math.sqrt(dx * dx + dy * dy);
    d = Math.min(d, L1 + L2 - 0.01);
    var a = (L1 * L1 - L2 * L2 + d * d) / (2 * d), h = Math.sqrt(Math.max(0, L1 * L1 - a * a));
    var mx = hoft[0] + a * dx / d, my = hoft[1] + a * dy / d, px = -dy / d, py = dx / d;
    if (px < 0) { px = -px; py = -py; }
    var knae = [mx + h * px, my + h * py];
    dragLinje(g, hoft[0], hoft[1], knae[0], knae[1], byxa, 1, BR, HJ);
    dragLinje(g, knae[0], knae[1], fot[0], fot[1], byxa, 1, BR, HJ);
    fyllRad(g, Math.round(fot[1]), Math.round(fot[0]) - 1, Math.round(fot[0]) + 2, stovel, BR, HJ);
  }

  var TOMTE_HUVUD = [   // sidoprofil, tittar åt höger: mössa med tofs bakåt, vitt hår och skägg, näsa längst fram
    '..RRRR....', '.RRRRRR...', 'WRRRRRRR..', '.WWWWWWWW.', '.WWSSSSS..',
    '.WWSSSKSS.', '.WWWWWWWW.', '..WWWWWWW.', '...WWWWW..'
  ];
  var TOMTE_HUVUD_FRAM = [   // tittar mot betraktaren
    '...RRRR...', '..RRRRRR..', '.RRRRRRRRW', '.WWWWWWWW.', '.WSSSSSSW.',
    '.WSKSSKSW.', '.WWWSSWWW.', '.WWWWWWWW.', '..WWWWWW..'
  ];
  function spegla(rader) { return rader.map(function (r) { return r.split('').reverse().join(''); }); }
  // riktning: 0 = tittar framåt (åt höger), 1 = tittar mot betraktaren, 2 = tittar bakåt (åt vänster)
  function huvudRuta(riktning, skala) {
    var r;
    if (riktning === 1) { r = TOMTE_HUVUD_FRAM.slice(); }
    else { r = TOMTE_HUVUD.slice(); if (riktning === 2) r = spegla(r); }
    return rita(r, skala, true);
  }
  function huvudBlad(skala) {
    var huvuden = []; for (var d = 0; d < 3; d++) huvuden.push(huvudRuta(d, skala));
    var hbr = huvuden[0].width, hhj = huvuden[0].height;
    var blad = document.createElement('canvas'); blad.width = hbr * huvuden.length; blad.height = hhj;
    var x = blad.getContext('2d'); huvuden.forEach(function (c, i) { x.drawImage(c, i * hbr, 0); });
    return { blad: blad, br: hbr, hj: hhj };
  }

  var LUVA = ['....WWW....', '....WWW....', '....RRR....', '...RRRRR...', '..RRRRRRR..', '.RRRRRRRRR.', 'WWWWWWWWWWW'];
  var GRAN = ['.....Y.....', '....GGG....', '...GGGGG...', '....GGG....', '...GGGGG...', '..GGGGGGG..', '...GGGGG...',
              '..GGGGGGG..', '.GGGGGGGGG.', '..GGGGGGG..', '.GGGGGGGGG.', 'GGGGGGGGGGG', '.....BB....', '.....BB....',
              '..RRR.HHH..', '..RWR.HDH..', '..RRR.HHH..'];
  function granMedPrickar(skala) {
    var c = rita(GRAN, skala), x = c.getContext('2d');
    [[4,3,'#ffd378'],[6,5,'#f8aab6'],[3,7,'#8edded'],[7,9,'#ffd378'],[2,10,'#f8aab6'],[6,11,'#8edded']].forEach(function (p) {
      x.fillStyle = p[2]; x.fillRect(p[0] * skala, p[1] * skala, skala, skala);
    });
    return c;
  }

  // ========================================================================
  // Cyklande tomte (Cykelpotential) - kropp + cykel i samma bildruta, huvud
  // som eget lager ovanpå.
  // ========================================================================
  var CBR = 28, CHJ = 26, CHUVUD_X = 9;
  function byggCykel() {
    var HJUL_R = 5, HJUL_Y = CHJ - 1 - HJUL_R, BAK_X = 6, FRAM_X = 22;
    var VEV = [13, HJUL_Y + 1], HOFT = [10, 12], STYRE = [20, 12];
    function cykelRuta(fas, skala) {
      var cykel = nyttRutnat(CBR, CHJ), tomte = nyttRutnat(CBR, CHJ);
      var vinkel = fas * 45 * Math.PI / 180, vx = Math.cos(vinkel) * 3, vy = Math.sin(vinkel) * 3;
      var ped1 = [VEV[0] + vx, VEV[1] + vy], ped2 = [VEV[0] - vx, VEV[1] - vy];
      ritaHjul(cykel, BAK_X, HJUL_Y, fas * 22.5, HJUL_R, CBR, CHJ);
      ritaHjul(cykel, FRAM_X, HJUL_Y, fas * 22.5, HJUL_R, CBR, CHJ);
      var SADEL = [9, 13], STYRESTAV = [19, 12], GAFFEL = [20, 12];
      dragLinje(cykel, BAK_X, HJUL_Y, VEV[0], VEV[1], 'D', 0, CBR, CHJ);
      dragLinje(cykel, BAK_X, HJUL_Y, SADEL[0], SADEL[1], 'D', 0, CBR, CHJ);
      dragLinje(cykel, SADEL[0], SADEL[1], VEV[0], VEV[1], 'D', 0, CBR, CHJ);
      dragLinje(cykel, SADEL[0], SADEL[1], STYRESTAV[0], STYRESTAV[1] + 1, 'D', 0, CBR, CHJ);
      dragLinje(cykel, STYRESTAV[0], STYRESTAV[1] + 3, VEV[0], VEV[1], 'D', 0, CBR, CHJ);
      dragLinje(cykel, GAFFEL[0] - 1, GAFFEL[1] + 1, FRAM_X, HJUL_Y, 'D', 0, CBR, CHJ);
      dragLinje(cykel, GAFFEL[0] - 1, GAFFEL[1] + 1, GAFFEL[0] - 1, GAFFEL[1] - 1, 'D', 0, CBR, CHJ);
      fyllRad(cykel, GAFFEL[1] - 1, GAFFEL[0] - 2, GAFFEL[0] + 1, 'N', CBR, CHJ);
      fyllRad(cykel, SADEL[1], SADEL[0] - 2, SADEL[0] + 1, 'N', CBR, CHJ);
      fyllRad(cykel, SADEL[1] + 1, SADEL[0] - 1, SADEL[0], 'N', CBR, CHJ);
      sattPx(cykel, FRAM_X + 1, 14, 'Y', CBR, CHJ); sattPx(cykel, FRAM_X + 2, 14, 'Y', CBR, CHJ);
      dragLinje(cykel, VEV[0], VEV[1], ped1[0], ped1[1], 'N', 0, CBR, CHJ);
      dragLinje(cykel, VEV[0], VEV[1], ped2[0], ped2[1], 'N', 0, CBR, CHJ);

      ritaBen(tomte, HOFT, ped2, 'Q', 'U', CBR, CHJ);
      fyllRad(tomte, 9, 11, 16, 'R', CBR, CHJ);
      fyllRad(tomte, 10, 10, 17, 'R', CBR, CHJ);
      fyllRad(tomte, 11, 9, 17, 'R', CBR, CHJ);
      fyllRad(tomte, 12, 8, 17, 'N', CBR, CHJ);
      sattPx(tomte, 16, 12, 'Y', CBR, CHJ); sattPx(tomte, 17, 12, 'Y', CBR, CHJ);
      fyllRad(tomte, 13, 8, 15, 'R', CBR, CHJ);
      ritaBen(tomte, HOFT, ped1, 'R', 'B', CBR, CHJ);
      dragLinje(tomte, 14, 9, STYRE[0], STYRE[1], 'R', 2, CBR, CHJ);
      sattPx(tomte, STYRE[0] + 1, STYRE[1], 'S', CBR, CHJ); sattPx(tomte, STYRE[0] + 1, STYRE[1] + 1, 'S', CBR, CHJ);

      var cb = rita(cykel.map(function (r) { return r.join(''); }), skala, false);
      var ct = rita(tomte.map(function (r) { return r.join(''); }), skala, true);
      var c = document.createElement('canvas'); c.width = ct.width; c.height = ct.height;
      var x = c.getContext('2d'); x.drawImage(cb, skala, skala); x.drawImage(ct, 0, 0);
      return c;
    }
    var skala = 4, rutor = []; for (var f = 0; f < 8; f++) rutor.push(cykelRuta(f, skala));
    var br = rutor[0].width, hj = rutor[0].height;
    var blad = document.createElement('canvas'); blad.width = br * rutor.length; blad.height = hj;
    var x = blad.getContext('2d'); rutor.forEach(function (c, i) { x.drawImage(c, i * br, 0); });
    return { blad: blad, br: br, hj: hj, antal: rutor.length, huvud: huvudBlad(skala), huvudX: CHUVUD_X };
  }

  // ========================================================================
  // Gående tomte (de flesta övriga teman) - samma kropp som cykel-tomten,
  // men benen går istället för att trampa. Rekvisitan (propFn) ritas in i
  // samma rutnät och skiljer temana åt.
  // ========================================================================
  var GBR = 30, GHJ = 26, GHOFT = [11, 12], GHUVUD_X = 10, GSKALA = 4;
  function gangRuta(fas, propFn) {
    var g = nyttRutnat(GBR, GHJ), t = fas * 2 * Math.PI, groundY = 23, amp = 6, midX = 11;
    var fotFram = [midX + Math.sin(t) * amp, groundY - Math.max(0, Math.sin(t)) * 2.2];
    var fotBak  = [midX + Math.sin(t + Math.PI) * amp, groundY - Math.max(0, Math.sin(t + Math.PI)) * 2.2];
    ritaBen(g, GHOFT, fotBak, 'Q', 'U', GBR, GHJ);
    fyllRad(g, 9, 12, 17, 'R', GBR, GHJ);
    fyllRad(g, 10, 11, 18, 'R', GBR, GHJ);
    fyllRad(g, 11, 10, 18, 'R', GBR, GHJ);
    fyllRad(g, 12, 9, 18, 'N', GBR, GHJ);
    sattPx(g, 17, 12, 'Y', GBR, GHJ); sattPx(g, 18, 12, 'Y', GBR, GHJ);
    fyllRad(g, 13, 9, 16, 'R', GBR, GHJ);
    ritaBen(g, GHOFT, fotFram, 'R', 'B', GBR, GHJ);
    if (propFn) propFn(g, fas, GBR, GHJ);
    return rita(g.map(function (r) { return r.join(''); }), GSKALA, true);
  }
  function byggGangare(propFn, benSteg) {
    var rutor = []; for (var f = 0; f < benSteg; f++) rutor.push(gangRuta(f / benSteg, propFn));
    var br = rutor[0].width, hj = rutor[0].height;
    var blad = document.createElement('canvas'); blad.width = br * rutor.length; blad.height = hj;
    var x = blad.getContext('2d'); rutor.forEach(function (c, i) { x.drawImage(c, i * br, 0); });
    return { blad: blad, br: br, hj: hj, antal: rutor.length, huvud: huvudBlad(GSKALA), huvudX: GHUVUD_X };
  }

  // ---- Rekvisita (ritas in i gångfigurens rutnät) -----------------------
  // knyte/sack/lykta/portfolj/bok/pepparkakshus/platta ersattes av egna scenfigurer (se
  // avsnittet Scenfigurer längre ner) - ingen rekvisita är det enda som är kvar på gångcykeln.
  var PROPFN = { ingen: null };

  // ========================================================================
  // Fordon (eget skal, huvudet bakat in direkt i varje bildruta i stället
  // för som ett separat lager) - återanvänder ritaHjul för hjulen.
  // ========================================================================
  function byggFordon(rita_kaross, BR, HJ, hjulpar, skala, farg_rorelselos) {
    var rutor = [];
    for (var f = 0; f < 8; f++) {
      var g = nyttRutnat(BR, HJ);
      rita_kaross(g, f / 8, BR, HJ);
      var utan_hjul = rita(g.map(function (r) { return r.join(''); }), skala, false);
      hjulpar.forEach(function (h) {
        var gh = nyttRutnat(BR, HJ);
        ritaHjul(gh, h[0], h[1], f * 22.5, h[2], BR, HJ);
        var chjul = rita(gh.map(function (r) { return r.join(''); }), skala, false);
        var ny = document.createElement('canvas'); ny.width = utan_hjul.width; ny.height = utan_hjul.height;
        var x = ny.getContext('2d'); x.drawImage(utan_hjul, 0, 0); x.drawImage(chjul, 0, 0);
        utan_hjul = ny;
      });
      rutor.push(utan_hjul);
    }
    var br = rutor[0].width, hj = rutor[0].height;
    var blad = document.createElement('canvas'); blad.width = br * rutor.length; blad.height = hj;
    var x = blad.getContext('2d'); rutor.forEach(function (c, i) { x.drawImage(c, i * br, 0); });
    return { blad: blad, br: br, hj: hj, antal: rutor.length, huvud: null };
  }
  function byggLastbil() {
    var BR = 40, HJ = 24, skala = 4;
    return byggFordon(function (g) {
      fyllRad(g, 7, 3, 12, 'R', BR, HJ);
      for (var y = 8; y <= 13; y++) fyllRad(g, y, 3, 12, 'R', BR, HJ);
      fyllRad(g, 9, 5, 10, 'H', BR, HJ);
      fyllRad(g, 14, 3, 36, 'N', BR, HJ);
      [[15, 'G'], [23, 'H'], [30, 'W']].forEach(function (p) {
        for (var y2 = 8; y2 <= 13; y2++) fyllRad(g, y2, p[0], p[0] + 6, p[1], BR, HJ);
      });
      stampla(g, ['..RRR..', '.RRRRR.', 'WWWWWWW'], 5, 3, BR, HJ);
    }, BR, HJ, [[9, 17, 4], [33, 17, 4]], skala);
  }
  function byggFigur(namn) {
    if (namn === 'cykel') return byggCykel();
    if (namn === 'lastbil') return byggLastbil();
    var rekvisita = namn.replace(/^gang_/, '');
    return byggGangare(PROPFN[rekvisita] || null, 16);
  }

  // ========================================================================
  // Scenfigurer: egna, skriptade händelseförlopp (en stork, mösskast, en dörr
  // som öppnas osv.) i stället för en upprepande gångcykel med rekvisita.
  // Varje scen bygger sina egna sprites (egen lokal palett, ingen krock med
  // PAL/rita() ovan eller andra scener - allt är funktionsscopeat) och
  // levererar bara EN sak: hur en bildruta ritas (rita(x,t,W), sant så länge
  // förloppet pågår, falskt när det är slut). Resten - visa/dölja, paus
  // mellan varven, minska rörelse, storleksändring - sköts gemensamt av
  // korScen() nedan, oavsett vilken scen det gäller.
  // ========================================================================

  // Generell spelare för scenfigurer. scen: { hojd, mark, kvar (behåll sista
  // bilden under pausen - annars tomt), nollstall(), rita(x,t,W), stilla(x,W) }.
  function korScen(scen) {
    var c = document.createElement('canvas');
    c.className = 'jul-tomte'; c.setAttribute('aria-hidden', 'true');
    c.height = scen.hojd;
    c.style.cssText = 'width:100%; image-rendering:pixelated;';
    document.body.appendChild(c);
    var x = c.getContext('2d'), t = 0, vantar = 10, timer = null;

    function bredd() { return document.documentElement.clientWidth || 640; }
    c.width = bredd();

    function bakgrund() {
      x.clearRect(0, 0, c.width, c.height);
      x.fillStyle = '#aab4bb'; x.fillRect(0, scen.mark, c.width, 2);
    }
    function visaStilla() {
      bakgrund();
      if (scen.stilla) scen.stilla(x, c.width);
    }

    window.addEventListener('resize', function () {
      if (bredd() === c.width) return;
      c.width = bredd();
      if (!timer) visaStilla();
    });

    if (minskaRorelse) { visaStilla(); return; }   // stillbild, ingen animering

    function steg() {
      if (document.hidden) return;
      if (vantar > 0) { vantar--; return; }
      if (t === 0 && scen.nollstall) scen.nollstall();
      bakgrund();
      if (scen.rita(x, t, c.width)) { t++; }
      else { t = 0; vantar = 40; if (!scen.kvar) x.clearRect(0, 0, c.width, c.height); }
    }
    function starta() {
      if (timer) return;
      t = 0; vantar = 10;
      timer = setInterval(steg, 50);
    }
    function stoppa() {
      if (timer) { clearInterval(timer); timer = null; }
      x.clearRect(0, 0, c.width, c.height);
    }

    var paAnda = document.body.classList.contains('jul-pa');
    if (paAnda) starta();
    new MutationObserver(function () {
      var nu = document.body.classList.contains('jul-pa');
      if (nu === paAnda) return;
      paAnda = nu;
      if (nu) starta(); else stoppa();
    }).observe(document.body, { attributes: true, attributeFilter: ['class'] });
  }

  // ---- Tomte med barnvagn (ersätter \"knyte\"): en stork flyger in och släpper en nisse i vagnen. ----
  function byggScenBarnvagn() {
    var PAL = { R:'#c8102e', W:'#ffffff', S:'#f1c9a5', K:'#2b2b2b', B:'#5a3a1e', N:'#424242', Y:'#ffd378', D:'#158daf',
               H:'#8edded', E:'#e8641e', A:'#d5dbdf', G:'#2e7d32', L:'#1b5e20', P:'#f8aab6', C:'#4a5568', J:'#2d3544',
               M:'#1f2f5a', F:'#aab4bb', Q:'#8a5a2e' };
    function spr(g, s) {
      s = s || 4;
      var h = g.length, w = Math.max.apply(null, g.map(function (r) { return r.length; }));
      var c = document.createElement('canvas'); c.width = (w + 2) * s; c.height = (h + 2) * s;
      var q = c.getContext('2d');
      function f(r, i) { return r >= 0 && r < h && !!PAL[g[r].charAt(i)]; }
      for (var r = -1; r <= h; r++) for (var i = -1; i <= w; i++) {
        if (f(r, i)) q.fillStyle = PAL[g[r].charAt(i)];
        else if (f(r - 1, i) || f(r + 1, i) || f(r, i - 1) || f(r, i + 1)) q.fillStyle = '#424242';
        else continue;
        q.fillRect((i + 1) * s, (r + 1) * s, s, s);
      }
      return c;
    }
    function ruta(x, farg, a, b, w, h) { x.fillStyle = farg; x.fillRect(a, b, w, h); }

    var HUV = ['..RRRR....','.RRRRRR...','WRRRRRRR..','.WWWWWWWW.','.WWSSSSS..','.WWSSSKSS.','.WWWWWWWW.','..WWWWWWW.','...WWWWW..'];
    var KR = ['.RRRRRRR..','RRRRRRRR..','RRRRRRRRRS','NNNNNNYN..','.RRRRRRR..'];
    var GA = spr(HUV.concat(KR, ['.RR...RR..','RR.....RR.','BB.....BBB'])),
        GB = spr(HUV.concat(KR, ['...RRR....','...RRR....','...BBBB...']));
    var NISSE = spr(['....Y..','..GG...','.GGGG..','.LLLLL.','SSKSKSS','.PSSSP.','GGGLGGG','SKKYKKS','.GGGGG.','.BB.BB.']);

    function stork(v) {
      var W = 46, H = 28, g = [];
      for (var y = 0; y < H; y++) g.push(new Array(W).fill('.'));
      function px(x, y, c) { x = Math.round(x); y = Math.round(y); if (x >= 0 && x < W && y >= 0 && y < H) g[y][x] = c; }
      function ln(a, b, c, d, f) { var n = Math.max(Math.abs(c - a), Math.abs(d - b), 1);
        for (var i = 0; i <= n; i++) px(a + (c - a) * i / n, b + (d - b) * i / n, f); }
      ln(11,15,1,17,'E'); ln(12,17,3,19,'E');
      for (var y = 10; y <= 18; y++) for (var x = 9; x <= 27; x++)
        if (Math.pow((x - 18) / 8.5, 2) + Math.pow((y - 14) / 3.6, 2) <= 1) px(x, y, 'W');
      ln(10,13,7,12,'K'); ln(10,14,7,13,'K'); ln(24,13,31,9,'W'); ln(24,14,31,10,'W'); ln(25,13,31,10,'W');
      for (var y2 = 7; y2 <= 11; y2++) for (var x2 = 30; x2 <= 34; x2++) if ((x2-32)*(x2-32) + (y2-9)*(y2-9) <= 5) px(x2, y2, 'W');
      px(33,8,'K'); ln(35,9,42,11,'E'); ln(35,10,39,11,'E');
      var t = [[10,1],[5,9],[10,25],[5,9]][v];
      for (var i2 = 0; i2 < 9; i2++) for (var k = 0; k <= 30; k++) {
        var u = k / 30, bx = 14 + i2, ex = t[0] + i2 * 0.6, ey = t[1] + i2 / 8;
        px(bx + (ex - bx) * u, 14 + (ey - 14) * u, u > 0.6 ? 'K' : (i2 > 5 ? 'A' : 'W'));
      }
      return spr(g.map(function (r) { return r.join(''); }));
    }
    var ST = [0, 1, 2, 3].map(stork);
    var VY = 138, LIGG = 126;
    var sx, pxx, by, fas, vant;
    function nollstall() { sx = -140; pxx = -500; by = 56; fas = 0; vant = 0; }
    function vagn(x, v) {
      function r(f, i, j, w, h) { ruta(x, f, v + i * 4, VY + j * 4, w * 4, h * 4); }
      r('#424242',-1,3,16,7); r('#158daf',0,4,14,5); r('#424242',10,-3,6,7); r('#158daf',11,-2,4,6); r('#8edded',0,4,14,1);
      r('#424242',1,10,3,3); r('#424242',10,10,3,3); r('#aab4bb',2,11,1,1); r('#aab4bb',11,11,1,1);
    }
    function figurer(x, g) {
      x.drawImage(g, sx, 190 - g.height);
      if (fas === 2) x.drawImage(NISSE, sx + 62, LIGG);
      if (fas === 1) {
        [[8,0],[20,4],[28,8]].forEach(function (r, i) { ruta(x, '#c8102e', 320 - r[0], by - 28 + i * 4, r[0] * 2, 4); });
        x.strokeStyle = '#424242'; x.lineWidth = 1; x.beginPath(); x.moveTo(294, by - 16); x.lineTo(320, by + 2);
        x.lineTo(346, by - 16); x.stroke(); x.drawImage(NISSE, 302, by);
      }
      vagn(x, sx + 58);
      ruta(x, '#424242', sx + 40, 162, 12, 4); ruta(x, '#424242', sx + 48, 158, 8, 4); ruta(x, '#424242', sx + 52, 154, 8, 4);
    }
    return {
      hojd: 194, mark: 190, kvar: false, nollstall: nollstall,
      rita: function (x, t, W) {
        var gar = false;
        if (fas === 0 && sx < 240) { sx += 3; gar = true; }
        pxx += 5;
        if (fas === 0 && sx >= 240 && pxx + 154 >= 302) fas = 1;
        if (fas === 1) { by += 2; if (by >= LIGG) { by = LIGG; fas = 2; } }
        if (fas === 2) { vant++; if (vant > 30) { sx += 3; gar = true; } }
        figurer(x, gar && t % 12 < 6 ? GA : GB);
        if (pxx < W) {
          x.drawImage(ST[Math.floor(t / 3) % 4], pxx, 0);
          if (fas === 0) { ruta(x, '#424242', pxx + 170, 48, 2, 12); x.drawImage(NISSE, pxx + 154, 56); }
        }
        return sx < W;
      },
      stilla: function (x) { nollstall(); sx = 240; fas = 2; figurer(x, GB); }
    };
  }

  // ---- Tomten tar studenten (ersätter \"bok\"): hoppar och kastar mössan bland konfetti. ----
  function byggScenStudenten() {
    var PAL = { R:'#c8102e', W:'#ffffff', S:'#f1c9a5', K:'#2b2b2b', B:'#5a3a1e', N:'#424242', Y:'#ffd378', D:'#158daf',
               H:'#8edded', E:'#e8641e', A:'#d5dbdf', G:'#2e7d32', L:'#1b5e20', P:'#f8aab6', C:'#4a5568', J:'#2d3544',
               M:'#1f2f5a', F:'#aab4bb', Q:'#8a5a2e' };
    function spr(g, s) {
      s = s || 4;
      var h = g.length, w = Math.max.apply(null, g.map(function (r) { return r.length; }));
      var c = document.createElement('canvas'); c.width = (w + 2) * s; c.height = (h + 2) * s;
      var q = c.getContext('2d');
      function f(r, i) { return r >= 0 && r < h && !!PAL[g[r].charAt(i)]; }
      for (var r = -1; r <= h; r++) for (var i = -1; i <= w; i++) {
        if (f(r, i)) q.fillStyle = PAL[g[r].charAt(i)];
        else if (f(r - 1, i) || f(r + 1, i) || f(r, i - 1) || f(r, i + 1)) q.fillStyle = '#424242';
        else continue;
        q.fillRect((i + 1) * s, (r + 1) * s, s, s);
      }
      return c;
    }
    function ruta(x, farg, a, b, w, h) { x.fillStyle = farg; x.fillRect(a, b, w, h); }

    var TOPP = ['..WWWWWW..','.WWSSSSWW.','.WSSSSSSW.','.WSKSSKSW.','.WWWSSWWW.','.WWWWWWWW.','..WWWWWW..','.RRWWWWRR.','RRRRRRRRRR','SNNNYYNNNS','..RRRRRR..'];
    var GA = spr(TOPP.concat(['..RR..RR..','.BBB..BBB.'])), GB = spr(TOPP.concat(['...RRRR...','..BBBBBB..']));
    var MOSSA = spr(['...WWWWWW...','.WWWWWWWWWW.','.KKKKYDKKKK.','..KKKKKKKK..']);   // studentmössa
    var konf = [], FARG = ['#c8102e','#ffd378','#158daf','#2e7d32','#f8aab6'];
    function figur(x, sx, g, t) {
      var hopp = t >= 85 && t < 105 ? Math.sin((t - 85) / 20 * Math.PI) * 24 : 0;
      var sy = 196 - g.height - hopp, m = MOSSA, mx = sx + (g.width - m.width) / 2, my = sy - 12;
      x.drawImage(g, sx, sy);
      if (t >= 90 && t < 145) {
        var u = (t - 90) / 55; my = 192 - g.height - 8 - Math.sin(u * Math.PI) * 110;
        x.save(); x.translate(mx + m.width / 2, my + m.height / 2); x.rotate(u * Math.PI * 4);
        x.drawImage(m, -m.width / 2, -m.height / 2); x.restore();
      } else x.drawImage(m, mx, my);
    }
    return {
      hojd: 196, mark: 192, kvar: false,
      nollstall: function () { konf = []; },
      rita: function (x, t, W) {
        var sx = t < 75 ? -60 + t * 4.8 : 300, gar = t < 75;
        if (t > 170) { sx = 300 + (t - 170) * 5; gar = true; }
        figur(x, sx, gar && t % 8 < 4 ? GB : GA, t);
        if (t === 92) for (var i = 0; i < 60; i++)
          konf.push({ x: 324, y: 120, vx: (Math.random() - 0.5) * 9, vy: -3 - Math.random() * 6, f: FARG[i % 5] });
        konf.forEach(function (k) {
          k.x += k.vx; k.y += k.vy; k.vy += 0.3; k.vx *= 0.97; if (k.vy > 2) k.vy = 2;
          if (k.y < 188) ruta(x, k.f, k.x, k.y, 4, 4);
        });
        return sx < W;
      },
      stilla: function (x) { figur(x, 300, GA, 0); }
    };
  }

  // ---- Tomte med portfölj (ny teckning, samma figur-nyckel): går förbi, stannar till, fortsätter. ----
  function byggScenPortfolj() {
    var PAL = { R:'#c8102e', W:'#ffffff', S:'#f1c9a5', K:'#2b2b2b', B:'#5a3a1e', N:'#424242', Y:'#ffd378', D:'#158daf',
               H:'#8edded', E:'#e8641e', A:'#d5dbdf', G:'#2e7d32', L:'#1b5e20', P:'#f8aab6', C:'#4a5568', J:'#2d3544',
               M:'#1f2f5a', F:'#aab4bb', Q:'#8a5a2e' };
    function spr(g, s) {
      s = s || 4;
      var h = g.length, w = Math.max.apply(null, g.map(function (r) { return r.length; }));
      var c = document.createElement('canvas'); c.width = (w + 2) * s; c.height = (h + 2) * s;
      var q = c.getContext('2d');
      function f(r, i) { return r >= 0 && r < h && !!PAL[g[r].charAt(i)]; }
      for (var r = -1; r <= h; r++) for (var i = -1; i <= w; i++) {
        if (f(r, i)) q.fillStyle = PAL[g[r].charAt(i)];
        else if (f(r - 1, i) || f(r + 1, i) || f(r, i - 1) || f(r, i + 1)) q.fillStyle = '#424242';
        else continue;
        q.fillRect((i + 1) * s, (r + 1) * s, s, s);
      }
      return c;
    }

    var TOPP = ['..RRRR','.RRRRRR','WRRRRRRR','.WWWWWWWW','.WWSSSSS','.WWSSSKSS','.WWWWWWWW','..WWWWWWW','...WWWWW','.CCJJCWW','CCCJJCWRC','CCCSSCCRC','CCCCCCCCC','.CCCCCCC'];
    var GA = spr(TOPP.concat(['.JJ...JJ','JJ.....JJ','KK.....KKK'])), GB = spr(TOPP.concat(['...JJJ','...JJJ','...KKKK']));
    var PORT = spr(['..NNN..','QQQQQQQ','QQQYQQQ','QQQQQQQ']);
    function figur(x, sx, g) { x.drawImage(g, sx, 20); x.drawImage(PORT, sx + 2, 68); }
    return {
      hojd: 96, mark: 92, kvar: false, nollstall: function () {},
      rita: function (x, t, W) {
        var sx, gar = true;
        if (t < 90) sx = -70 + t * 3.6; else if (t < 130) { sx = 254; gar = false; } else sx = 254 + (t - 130) * 3.6;
        figur(x, sx, gar && t % 8 < 4 ? GB : GA);
        return sx < W;
      },
      stilla: function (x) { figur(x, 24, GA); }
    };
  }

  // ---- Tomte med pepparkakshus (ny teckning, samma figur-nyckel): huset står kvar, tomten går in,
  // tittar ut genom fönstret och går ut igen. ----
  function byggScenPepparkakshus() {
    var PAL = { R:'#c8102e', W:'#ffffff', S:'#f1c9a5', K:'#2b2b2b', B:'#5a3a1e', N:'#424242', Y:'#ffd378', D:'#158daf',
               H:'#8edded', E:'#e8641e', A:'#d5dbdf', G:'#2e7d32', L:'#1b5e20', P:'#f8aab6', C:'#4a5568', J:'#2d3544',
               M:'#1f2f5a', F:'#aab4bb', Q:'#8a5a2e' };
    function spr(g, s) {
      s = s || 4;
      var h = g.length, w = Math.max.apply(null, g.map(function (r) { return r.length; }));
      var c = document.createElement('canvas'); c.width = (w + 2) * s; c.height = (h + 2) * s;
      var q = c.getContext('2d');
      function f(r, i) { return r >= 0 && r < h && !!PAL[g[r].charAt(i)]; }
      for (var r = -1; r <= h; r++) for (var i = -1; i <= w; i++) {
        if (f(r, i)) q.fillStyle = PAL[g[r].charAt(i)];
        else if (f(r - 1, i) || f(r + 1, i) || f(r, i - 1) || f(r, i + 1)) q.fillStyle = '#424242';
        else continue;
        q.fillRect((i + 1) * s, (r + 1) * s, s, s);
      }
      return c;
    }
    function ruta(x, farg, a, b, w, h) { x.fillStyle = farg; x.fillRect(a, b, w, h); }

    var HUV = ['..RRRR....','.RRRRRR...','WRRRRRRR..','.WWWWWWWW.','.WWSSSSS..','.WWSSSKSS.','.WWWWWWWW.','..WWWWWWW.','...WWWWW..'];
    var T = HUV.concat(['.RRRRRRR..','RRRRRRRR..','RRRRRRRRRS','NNNNNNYN..','.RRRRRRR..']);
    var GA = spr(T.concat(['.RR...RR..','RR.....RR.','BB.....BBB']), 3), GB = spr(T.concat(['...RRR....','...RRR....','...BBBB...']), 3);
    var NED = ['.RRWWWWRR.','RRRRRRRRRR','SNNNYYNNNS','..RRRRRR..','..RR..RR..','.BBB..BBB.'];
    var FRAM = spr(['...RRRR...','..RRRRRR..','.RRRRRRRRW','.WWWWWWWW.','.WSSSSSSW.','.WSKSSKSW.','.WWWSSWWW.','.WWWWWWWW.','..WWWWWW..'].concat(NED), 3);
    var BAK = spr(['...RRRR...','..RRRRRR..','.RRRRRRRRW','.WWWWWWWW.','.WWWWWWWW.','.WWWWWWWW.','..WWWWWW..'].concat(NED), 3);
    var DX = 326, M = 142;                           // dörrens läge (i husets egna koordinater) och marken
    // u är scenens tidslinje: 0-58 går fram, 58-86 går in, 86-140 inne, 140-170 ut, därefter går han vidare
    function hus(x, u, t) {
      var r = function (f, a, b, w, h) { ruta(x, f, a, b, w, h); };
      var oppen = (u >= 58 && u < 86) || (u >= 140 && u < 168), inne = u >= 86 && u < 140;
      r('#424242',346,28,18,32); r('#8a4f24',349,31,12,29);
      if (u >= 86 && u < 200) for (var i = 0; i < 3; i++) { var p = (t + i * 11) % 33; r('#aab4bb', 352 + Math.sin(p / 7) * 5, 24 - p * 0.7, 6, 6); }
      r('#424242',256,70,128,72); r('#b5713a',260,70,120,72);
      for (var i2 = 0; i2 < 40; i2 += 4) { var bw = Math.round(144 * (i2 + 4) / 40 / 8) * 8; r('#424242', 320 - bw / 2 - 4, 34 + i2 - 4, bw + 8, 8); }
      for (var i3 = 0; i3 < 40; i3 += 4) { var bw2 = Math.round(144 * (i3 + 4) / 40 / 8) * 8;
        r('#8a4f24', 320 - bw2 / 2, 34 + i3, bw2, 4); r('#ffffff', 320 - bw2 / 2, 34 + i3, 8, 4); r('#ffffff', 320 + bw2 / 2 - 8, 34 + i3, 8, 4); }
      for (var i4 = -72; i4 < 72; i4 += 16) { r('#ffffff', 320 + i4, 70, 16, 6); r('#ffffff', 320 + i4 + 4, 76, 8, 4); }
      r('#c8102e',304,54,8,8); r('#2e7d32',316,54,8,8); r('#f8aab6',328,54,8,8);
      r('#ffffff',266,86,38,34); r(inne ? '#ffd378' : '#4a6272',270,90,30,26);
      if (inne && u > 100 && u < 128) { x.save(); x.beginPath(); x.rect(270,90,30,26); x.clip(); x.drawImage(FRAM,267,90); x.restore(); }
      r('#ffffff',283,90,3,26); r('#ffffff',270,101,30,3);
      r('#ffffff',DX-4,82,44,60);
      if (oppen) { r('#ffd378',DX,86,36,56); r('#424242',DX+36,86,12,56); r('#5a3a1e',DX+38,89,8,50); }
      else { r('#5a3a1e',DX,86,36,56); r('#ffd378',DX+26,114,5,5); r('#2e7d32',DX+10,95,16,5); r('#c8102e',DX+16,100,5,5); }
      r('#ffffff',248,M,144,4); r('#aab4bb',248,M+4,144,2);
    }
    function idorr(x, img, k0) {
      var k = 1 - k0 * 0.15; x.save(); x.beginPath(); x.rect(DX,86,36,56); x.clip();
      x.drawImage(img, DX + 18 - img.width * k / 2, M + 2 - img.height * k - k0 * 3, img.width * k, img.height * k); x.restore();
    }
    function lage(W) { return Math.max(-240, W - 40 - 392); }   // 40 = husets avstånd från högerkanten
    return {
      hojd: 150, mark: 142, kvar: true, nollstall: function () {},
      rita: function (x, t, W) {
        var ox = lage(W), start = -ox - 50, T1 = Math.max(1, Math.ceil((DX - start) / 5.5));
        var u = t < T1 ? 58 * t / T1 : t - T1 + 58, gang = t % 8 < 4 ? GB : GA, slut = false;
        x.save(); x.translate(ox, 0); hus(x, u, t);
        if (u < 58) x.drawImage(gang, start + t * (DX - start) / T1, M + 3 - gang.height);
        else if (u < 64) x.drawImage(BAK, DX, M + 3 - BAK.height);
        else if (u < 84) idorr(x, BAK, (u - 64) / 20);
        else if (u >= 142 && u < 162) idorr(x, FRAM, 1 - (u - 142) / 20);
        else if (u >= 162 && u < 170) x.drawImage(FRAM, DX, M + 3 - FRAM.height);
        else if (u >= 170) { var sx = DX + (u - 170) * 5.5; x.drawImage(gang, sx, M + 3 - gang.height); slut = sx > W - ox && u > 200; }
        x.restore();
        return !slut;
      },
      stilla: function (x, W) { x.save(); x.translate(lage(W), 0); hus(x, 0, 0); x.restore(); }
    };
  }

  // ---- Tomtepolis med ficklampa (ersätter \"lykta\"): lyser runt med en svepande ljuskägla. ----
  function byggScenFicklampa() {
    var PAL = { R:'#c8102e', W:'#ffffff', S:'#f1c9a5', K:'#2b2b2b', B:'#5a3a1e', N:'#424242', Y:'#ffd378', D:'#158daf',
               H:'#8edded', E:'#e8641e', A:'#d5dbdf', G:'#2e7d32', L:'#1b5e20', P:'#f8aab6', C:'#4a5568', J:'#2d3544',
               M:'#1f2f5a', F:'#aab4bb', Q:'#8a5a2e' };
    function spr(g, s) {
      s = s || 4;
      var h = g.length, w = Math.max.apply(null, g.map(function (r) { return r.length; }));
      var c = document.createElement('canvas'); c.width = (w + 2) * s; c.height = (h + 2) * s;
      var q = c.getContext('2d');
      function f(r, i) { return r >= 0 && r < h && !!PAL[g[r].charAt(i)]; }
      for (var r = -1; r <= h; r++) for (var i = -1; i <= w; i++) {
        if (f(r, i)) q.fillStyle = PAL[g[r].charAt(i)];
        else if (f(r - 1, i) || f(r + 1, i) || f(r, i - 1) || f(r, i + 1)) q.fillStyle = '#424242';
        else continue;
        q.fillRect((i + 1) * s, (r + 1) * s, s, s);
      }
      return c;
    }
    function ruta(x, farg, a, b, w, h) { x.fillStyle = farg; x.fillRect(a, b, w, h); }

    var TOPP = ['..RRRR....','.RRRRYR...','WRRRRRRR..','.WWWWWWWW.','.WWSSSSS..','.WWSSSKSS.','.WWWWWWWW.','..WWWWWWW.','...WWWWW..','.MMMMMMM..','MMMMMYMMMM','MMMMMMMMMS','NNNNNNYN..','.YYYYYYY..'];
    var GA = spr(TOPP.concat(['.MM...MM..','MM.....MM.','KK.....KKK'])), GB = spr(TOPP.concat(['...MMM....','...MMM....','...KKKK...']));
    function figur(x, sx, g, v) {
      var sy = 166 - g.height, hx = sx + 64, hy = sy + 50, L = 250, br = 0.17;
      x.save(); x.beginPath(); x.rect(0, 0, x.canvas.width, 162); x.clip(); x.globalAlpha = 0.5; x.fillStyle = '#ffd378';
      x.beginPath(); x.moveTo(hx, hy - 4); x.lineTo(hx + L * Math.cos(v - br), hy + L * Math.sin(v - br));
      x.lineTo(hx + L * Math.cos(v + br), hy + L * Math.sin(v + br)); x.lineTo(hx, hy + 4); x.fill(); x.restore();
      x.drawImage(g, sx, sy);
      ruta(x, '#424242', sx + 42, sy + 46, 18, 8); ruta(x, '#424242', sx + 58, sy + 42, 6, 16); ruta(x, '#ffd378', sx + 64, sy + 46, 4, 8);
    }
    return {
      hojd: 166, mark: 162, kvar: false, nollstall: function () {},
      rita: function (x, t, W) {
        var sx, gar = true;
        if (t < 60) sx = -50 + t * 3.5; else if (t < 200) { sx = 160; gar = false; } else sx = 160 + (t - 200) * 3.5;
        figur(x, sx, gar && t % 8 < 4 ? GB : GA, gar ? 0.2 : 0.05 + Math.sin((t - 60) / 22) * 0.38);
        return sx < W;
      },
      stilla: function (x) { figur(x, 24, GA, 0.2); }
    };
  }

  // ---- Tomte med pengasäck (ersätter \"sack\"): mynt studsar ur säcken och blir liggande. ----
  function byggScenPengasack() {
    var PAL = { R:'#c8102e', W:'#ffffff', S:'#f1c9a5', K:'#2b2b2b', B:'#5a3a1e', N:'#424242', Y:'#ffd378', D:'#158daf',
               H:'#8edded', E:'#e8641e', A:'#d5dbdf', G:'#2e7d32', L:'#1b5e20', P:'#f8aab6', C:'#4a5568', J:'#2d3544',
               M:'#1f2f5a', F:'#aab4bb', Q:'#8a5a2e' };
    function spr(g, s) {
      s = s || 4;
      var h = g.length, w = Math.max.apply(null, g.map(function (r) { return r.length; }));
      var c = document.createElement('canvas'); c.width = (w + 2) * s; c.height = (h + 2) * s;
      var q = c.getContext('2d');
      function f(r, i) { return r >= 0 && r < h && !!PAL[g[r].charAt(i)]; }
      for (var r = -1; r <= h; r++) for (var i = -1; i <= w; i++) {
        if (f(r, i)) q.fillStyle = PAL[g[r].charAt(i)];
        else if (f(r - 1, i) || f(r + 1, i) || f(r, i - 1) || f(r, i + 1)) q.fillStyle = '#424242';
        else continue;
        q.fillRect((i + 1) * s, (r + 1) * s, s, s);
      }
      return c;
    }
    function ruta(x, farg, a, b, w, h) { x.fillStyle = farg; x.fillRect(a, b, w, h); }

    var HUV = ['..RRRR....','.RRRRRR...','WRRRRRRR..','.WWWWWWWW.','.WWSSSSS..','.WWSSSKSS.','.WWWWWWWW.','..WWWWWWW.','...WWWWW..'];
    var T = HUV.concat(['.RRRRRRR..','RRRRRRRR..','RRRRRRRRRS','NNNNNNYN..','.RRRRRRR..']);
    var GA = spr(T.concat(['.RR...RR..','RR.....RR.','BB.....BBB'])), GB = spr(T.concat(['...RRR....','...RRR....','...BBBB...']));
    PAL.T = '#c49a62';                               // säckens färg
    var SACK = spr(['..TT.Y.TT..','...TYYYT...','....BBB....','...TTTTT...','.TTTTTTTTT.','TTTTYYYTTTT',
                    'TTTYYTYYTTT','TTTYTYTYTTT','TTTYYTYYTTT','TTTTYYYTTTT','.TTTTTTTTT.','..TTTTTTT..']);
    var MYNT = spr(['YY','YY']);
    var mynt = [];
    function steg(x, t, sx) {
      var sy = 50 - (t % 8 < 4 ? 2 : 0);
      x.drawImage(SACK, sx - 30, sy + 14);
      x.drawImage(t % 8 < 4 ? GB : GA, sx, sy);
      ruta(x, '#424242', sx + 2, sy + 26, 14, 12); ruta(x, '#424242', sx + 8, sy + 32, 16, 12);
      ruta(x, '#c8102e', sx + 12, sy + 32, 4, 8); ruta(x, '#c8102e', sx + 12, sy + 36, 12, 4);
      ruta(x, '#f1c9a5', sx + 4, sy + 28, 8, 8);
      if (t % 11 === 0) mynt.push({ x: sx - 10, y: sy + 10, vx: -1 - Math.random() * 1.8, vy: -4 - Math.random() * 2 });
      mynt.forEach(function (m) {
        m.vy += 0.7; m.x += m.vx; m.y += m.vy;
        if (m.y > 110) { m.y = 110; m.vx *= 0.6; m.vy = Math.abs(m.vy) > 2 ? -m.vy * 0.4 : 0; }
        x.drawImage(MYNT, m.x, m.y);
      });
    }
    return {
      hojd: 126, mark: 122, kvar: false,
      nollstall: function () { mynt = []; },
      rita: function (x, t, W) { var sx = -80 + t * 3; steg(x, t, sx); return sx < W + 60; },
      stilla: function (x) { mynt = []; steg(x, 0, 80); }
    };
  }

  // ---- Tomte i kollektivtrafiken (ersätter \"buss\"): renskjuts som stannar vid en hållplats
  // och plockar upp en nisse. ----
  function byggScenKollektivtrafik() {
    var PAL = { R:'#c8102e', W:'#ffffff', S:'#f1c9a5', K:'#2b2b2b', B:'#5a3a1e', N:'#424242', Y:'#ffd378', D:'#158daf',
               H:'#8edded', E:'#e8641e', A:'#d5dbdf', G:'#2e7d32', L:'#1b5e20', P:'#f8aab6', C:'#4a5568', J:'#2d3544',
               M:'#1f2f5a', F:'#aab4bb', Q:'#8a5a2e' };
    function spr(g, s) {
      s = s || 4;
      var h = g.length, w = Math.max.apply(null, g.map(function (r) { return r.length; }));
      var c = document.createElement('canvas'); c.width = (w + 2) * s; c.height = (h + 2) * s;
      var q = c.getContext('2d');
      function f(r, i) { return r >= 0 && r < h && !!PAL[g[r].charAt(i)]; }
      for (var r = -1; r <= h; r++) for (var i = -1; i <= w; i++) {
        if (f(r, i)) q.fillStyle = PAL[g[r].charAt(i)];
        else if (f(r - 1, i) || f(r + 1, i) || f(r, i - 1) || f(r, i + 1)) q.fillStyle = '#424242';
        else continue;
        q.fillRect((i + 1) * s, (r + 1) * s, s, s);
      }
      return c;
    }
    function ruta(x, farg, a, b, w, h) { x.fillStyle = farg; x.fillRect(a, b, w, h); }

    PAL.U = '#8a5a2e';                               // renens päls
    var TOM = spr(['..RRRR....','.RRRRRR...','WRRRRRRR..','.WWWWWWWW.','.WWSSSSS..','.WWSSSKSS.','.WWWWWWWW.','..WWWWWWW.','...WWWWW..','.RRRRRRR..','RRRRRRRR..','RRRRRRRRRS','NNNNNNYN..']);
    var NIS = spr(['....Y..','..GG...','.GGGG..','.LLLLL.','SSKSKSS','.PSSSP.','GGGLGGG','SKKYKKS','.GGGGG.','.BB.BB.']);
    var KR = ['..........B..B..','...........BB.B.','............BB..','...........UUU..','...........UUKU.','...........UUUUR','..........UUU...','W.UUUUUUUUUU....','.UUUUUUUUUUU....','..UUUUUUUUU.....'];
    var REN = [spr(KR.concat(['..U.U...U.U.....','.U...U.U...U....','.B...B.B...B....'])), spr(KR.concat(['...UU....UU.....','...UU....UU.....','...BB....BB.....']))];
    var M = 122, STOPP = 220;
    function skylt(x, sx) {
      ruta(x,'#424242',sx,40,6,82); ruta(x,'#424242',sx-14,14,34,34); ruta(x,'#1f5fbf',sx-11,17,28,28);
      ruta(x,'#ffffff',sx-6,23,18,13); ruta(x,'#1f5fbf',sx-4,25,6,5); ruta(x,'#1f5fbf',sx+4,25,6,5);
      ruta(x,'#ffffff',sx-4,36,4,4); ruta(x,'#ffffff',sx+6,36,4,4);
    }
    function slade(x, sx) {
      ruta(x,'#424242',sx-4,M-42,20,34); ruta(x,'#c8102e',sx,M-38,12,26); ruta(x,'#424242',sx+8,M-32,92,24);
      ruta(x,'#c8102e',sx+12,M-28,84,16); ruta(x,'#ffd378',sx+12,M-28,84,4); ruta(x,'#424242',sx+20,M-10,6,8);
      ruta(x,'#424242',sx+76,M-10,6,8); ruta(x,'#424242',sx,M-4,108,4); ruta(x,'#424242',sx+104,M-10,4,6); ruta(x,'#424242',sx+108,M-16,4,6);
    }
    function bild(x, t) {
      var sx, gar = true;
      if (t < 80) sx = -230 + (STOPP + 230) * (1 - Math.pow(1 - t / 80, 2));
      else if (t < 140) { sx = STOPP; gar = false; }
      else sx = STOPP + Math.pow((t - 140) / 8, 2) * 3 + (t - 140) * 2;
      skylt(x, STOPP - 22);
      x.drawImage(TOM, sx + 40, M - 84);
      var hopp = Math.min(1, Math.max(0, (t - 98) / 22)), satt = hopp >= 1;
      if (satt) x.drawImage(NIS, sx + 10, M - 68);
      slade(x, sx);
      var ren = REN[gar && t % 8 < 4 ? 0 : 1]; x.drawImage(ren, sx + 122, M + 4 - ren.height);
      x.strokeStyle = '#5a3a1e'; x.lineWidth = 2; x.beginPath(); x.moveTo(sx + 84, M - 36); x.lineTo(sx + 166, M - 30); x.stroke();
      if (!satt) {
        var nx = STOPP - 62, ny = M - 44;
        if (t > 84 && t < 98) ny -= (t % 6 < 3 ? 3 : 0);
        x.drawImage(NIS, nx + (STOPP + 10 - nx) * hopp, ny + (M - 68 - ny) * hopp - Math.sin(hopp * Math.PI) * 34);
      }
      return sx;
    }
    return {
      hojd: 126, mark: M, kvar: false, nollstall: function () {},
      rita: function (x, t, W) { return bild(x, t) < W + 20; },
      stilla: function (x) { bild(x, 130); }
    };
  }

  // ---- Tomte digital (ersätter \"platta\"): sätter sig vid datorn, skriver ut ett julkort
  // och går iväg med det. ----
  function byggScenDigital() {
    var PAL = { R:'#c8102e', W:'#ffffff', S:'#f1c9a5', K:'#2b2b2b', B:'#5a3a1e', N:'#424242', Y:'#ffd378', D:'#158daf',
               H:'#8edded', E:'#e8641e', A:'#d5dbdf', G:'#2e7d32', L:'#1b5e20', P:'#f8aab6', C:'#4a5568', J:'#2d3544',
               M:'#1f2f5a', F:'#aab4bb', Q:'#8a5a2e' };
    function spr(g, s) {
      s = s || 4;
      var h = g.length, w = Math.max.apply(null, g.map(function (r) { return r.length; }));
      var c = document.createElement('canvas'); c.width = (w + 2) * s; c.height = (h + 2) * s;
      var q = c.getContext('2d');
      function f(r, i) { return r >= 0 && r < h && !!PAL[g[r].charAt(i)]; }
      for (var r = -1; r <= h; r++) for (var i = -1; i <= w; i++) {
        if (f(r, i)) q.fillStyle = PAL[g[r].charAt(i)];
        else if (f(r - 1, i) || f(r + 1, i) || f(r, i - 1) || f(r, i + 1)) q.fillStyle = '#424242';
        else continue;
        q.fillRect((i + 1) * s, (r + 1) * s, s, s);
      }
      return c;
    }
    function ruta(x, farg, a, b, w, h) { x.fillStyle = farg; x.fillRect(a, b, w, h); }

    var HUV = ['..RRRR....','.RRRRRR...','WRRRRRRR..','.WWWWWWWW.','.WWSSSSS..','.WWSSKHKK.','.WWWWWWWW.','..WWWWWWW.','...WWWWW..','.RRRRRRR..','RRRRRRRR..','RRRRRRRRRS','NNNNNNYN..'];
    var SITT = spr(HUV.concat(['.RRRRRRRR.','.......RR.','.......RR.','.......BBB'])),
        GA = spr(HUV.concat(['.RRRRRRR..','.RR...RR..','RR.....RR.','BB.....BBB'])),
        GB = spr(HUV.concat(['.RRRRRRR..','...RRR....','...RRR....','...BBBB...']));
    var M = 132;
    function bild(x, t) {
      var r = function (f, a, b, w, h) { ruta(x, f, a, b, w, h); };
      function kort(a, b) {
        a = Math.round(a); b = Math.round(b);
        r('#424242',a,b,30,36); r('#ffffff',a+2,b+2,26,32); r('#ffd378',a+13,b+4,4,4);
        r('#2e7d32',a+12,b+8,6,6); r('#2e7d32',a+9,b+14,12,6); r('#2e7d32',a+6,b+20,18,6); r('#5a3a1e',a+13,b+26,4,4);
        r('#c8102e',a+5,b+31,20,2); r('#c8102e',a+11,b+16,3,3); r('#ffd378',a+17,b+21,3,3);
      }
      var sy = M - 72, sitter = t >= 40 && t < 180, skrivut = t >= 100 && t < 135;
      r('#5a3a1e',226,M-22,26,6); r('#5a3a1e',226,M-44,6,28); r('#5a3a1e',228,M-16,4,16);
      r('#424242',308,46,76,52); r('#16202c',312,50,68,44); r('#424242',342,98,8,10); r('#424242',330,104,32,4);
      if (t >= 55) {
        x.save(); x.beginPath(); x.rect(312,50,68,Math.min(44,(t-55)*2)); x.clip(); kort(331,54); x.restore();
      } else if (t >= 45) {
        for (var i = 0; i < 4; i++) r('#8edded', 318, 58 + i*8, 20 + (i*17 + t) % 30, 3);
      }
      if (skrivut) { x.save(); x.beginPath(); x.rect(390,0,60,90); x.clip(); kort(398, 90 - (t-100)*1.15); x.restore(); }
      r('#424242',262,108,180,6); r('#8a5a2e',264,109,176,4); r('#424242',266,114,5,18); r('#424242',434,114,5,18);
      r('#424242',392,88,44,20); r('#aab4bb',395,91,38,14); r('#424242',398,90,30,3);
      r(skrivut && t % 6 < 3 ? '#5ee07a' : '#2e7d32', 426,97,4,4);
      r('#424242',272,102,28,6);
      var sx = -50 + t / 40 * 278;
      if (t < 40) x.drawImage(t % 8 < 4 ? GB : GA, sx, sy);
      else if (sitter) {
        var ryck = t >= 45 && t < 100 && t % 6 < 3 ? 2 : 0;
        x.drawImage(SITT, 228, sy); r('#f1c9a5', 272, sy + 48 + ryck, 4, 4);
      } else {
        sx = 228 - (t - 180) * 5;
        x.save(); x.translate(sx + GA.width, sy); x.scale(-1, 1); x.drawImage(t % 8 < 4 ? GB : GA, 0, 0); x.restore();
        kort(sx - 18, M - 48); r('#f1c9a5', sx + 6, M - 28, 8, 8);
      }
      if (t >= 135 && t < 180) {
        var u = Math.min(1, (t - 135) / 20);
        kort(398 - 130 * u, 50 + 12 * u - Math.sin(u * Math.PI) * 30);
      }
      return sx;
    }
    return {
      hojd: 136, mark: M, kvar: false, nollstall: function () {},
      rita: function (x, t) { return bild(x, t) > -60 || t < 180; },
      stilla: function (x) { bild(x, 170); }
    };
  }

  // ---- Tomte företag (ny figur): en julpyntad företagsgata som tänds när tomten går förbi. ----
  function byggScenForetag() {
    var PAL = { R:'#c8102e', W:'#ffffff', S:'#f1c9a5', K:'#2b2b2b', B:'#5a3a1e', N:'#424242', Y:'#ffd378', D:'#158daf',
               H:'#8edded', E:'#e8641e', A:'#d5dbdf', G:'#2e7d32', L:'#1b5e20', P:'#f8aab6', C:'#4a5568', J:'#2d3544',
               M:'#1f2f5a', F:'#aab4bb', Q:'#8a5a2e' };
    function spr(g, s) {
      s = s || 4;
      var h = g.length, w = Math.max.apply(null, g.map(function (r) { return r.length; }));
      var c = document.createElement('canvas'); c.width = (w + 2) * s; c.height = (h + 2) * s;
      var q = c.getContext('2d');
      function f(r, i) { return r >= 0 && r < h && !!PAL[g[r].charAt(i)]; }
      for (var r = -1; r <= h; r++) for (var i = -1; i <= w; i++) {
        if (f(r, i)) q.fillStyle = PAL[g[r].charAt(i)];
        else if (f(r - 1, i) || f(r + 1, i) || f(r, i - 1) || f(r, i + 1)) q.fillStyle = '#424242';
        else continue;
        q.fillRect((i + 1) * s, (r + 1) * s, s, s);
      }
      return c;
    }
    function ruta(x, farg, a, b, w, h) { x.fillStyle = farg; x.fillRect(a, b, w, h); }

    var T = ['..RRRR....','.RRRRRR...','WRRRRRRR..','.WWWWWWWW.','.WWSSSSS..','.WWSSSKSS.','.WWWWWWWW.','..WWWWWWW.','...WWWWW..','.RRRRRRR..','RRRRRRRR..','RRRRRRRRRS','NNNNNNYN..','.RRRRRRR..'];
    var GA = spr(T.concat(['.RR...RR..','RR.....RR.','BB.....BBB']), 3), GB = spr(T.concat(['...RRR....','...RRR....','...BBBB...']), 3);
    var M = 152, FARG = ['#c8102e','#ffd378','#158daf','#2e7d32'];
    var a, tid = 0;
    function r(f, x, y, w, h) { ruta(a, f, x, y, w, h); }
    function hus(x, y, w, f) { r('#424242', x - 3, y - 3, w + 6, M - y + 3); r(f, x, y, w, M - y); }
    function snotak(x, y, w) {
      r('#424242', x - 6, y - 9, w + 12, 9); r('#ffffff', x - 4, y - 7, w + 8, 7);
      for (var i = 4; i < w - 6; i += 17) { var l = 4 + (i * 7) % 8; r('#ffffff', x + i, y, 6, l); r('#ffffff', x + i + 1, y + l, 4, 2); }
    }
    function slinga(x, y, w, p) {
      for (var i = 4, n = 0; i < w; i += 12, n++) {
        r('#2f4f2f', x + i - 4, y, 12, 2);
        r(p && (Math.floor(tid / 8) + n) % 3 ? FARG[n % 4] : '#8a8f94', x + i, y + 2, 4, 6);
      }
    }
    function krans(x, y) { r('#2e7d32',x+2,y,8,12); r('#2e7d32',x,y+2,12,8); r('#5a3a1e',x+4,y+4,4,4); r('#c8102e',x+3,y+9,6,4); }
    function fonster(x, y, w, h, p) { r('#ffffff',x-3,y-3,w+6,h+6); r(p ? '#ffd378' : '#4a6272',x,y,w,h); r('#ffffff',x+w/2-1,y,2,h); r('#ffffff',x-3,y+h+2,w+6,4); }
    function dorr(x, p) { r('#424242',x-2,M-40,24,40); r(p ? '#a0693a' : '#5a3a1e',x,M-38,20,38); krans(x+4,M-32); }
    function skylt(x, y, w, s) {
      r('#424242',x,y,w,16); r('#fff5cc',x+2,y+2,w-4,12);
      a.fillStyle = '#424242'; a.font = 'bold 10px monospace'; a.textAlign = 'center'; a.fillText(s, x + w / 2, y + 11);
    }
    function markis(x, y, w, f) {
      for (var i = 0; i < w; i += 12) { var c = (i / 12) % 2 ? '#ffffff' : f; r(c,x+i,y,Math.min(12,w-i),10); r(c,x+i+3,y+10,6,4); }
      r('#424242',x,y-3,w,3);
    }
    function bageri(x, p, namn) {
      hus(x,78,104,'#b5713a'); r('#8a4f24',x-3,69,110,9); snotak(x-2,70,108); skylt(x+14,50,76,namn); markis(x,82,104,'#c8102e');
      slinga(x,96,104,p); fonster(x+10,110,42,24,p); if (p) { r('#a0693a',x+16,124,12,8); r('#a0693a',x+36,122,10,10); } dorr(x+72,p);
    }
    function verkstad(x, p) {
      r('#424242',x+108,26,18,56); r('#8a5a2e',x+111,29,12,52); r('#ffffff',x+106,22,22,7);
      if (p) for (var i = 0; i < 3; i++) { var u = (tid + i * 9) % 27; r('#aab4bb', x + 113 + Math.sin(u / 6) * 5, 18 - u * 0.6, 7, 7); }
      for (var k = 0; k < 3; k++) for (var i = 0; i < 16; i += 4) {
        var w = 44 - i * 2.5, bx = x + k * 44;
        r('#424242',bx-2,80-i-6,w+4,6); r('#7d8a93',bx,80-i-4,w,4);
        r('#ffffff',bx + (i === 12 ? 0 : w - 10),80-i-4,i === 12 ? w : 10,3);
      }
      hus(x,80,132,'#aab4bb'); slinga(x,81,132,p); skylt(x+34,92,64,'VERKSTAD'); fonster(x+10,116,22,18,p); fonster(x+40,116,22,18,p);
      r('#424242',x+76,M-40,46,40); r(p ? '#ffd378' : '#5e6a72',x+79,M-37,40,37);
      if (!p) for (var i = 0; i < 5; i++) r('#424242',x+79,M-30+i*7,40,2);
      krans(x+93,M-52);
    }
    function butik(x, p) {
      hus(x,74,94,'#7fb8a4'); snotak(x,74,94); skylt(x+20,80,54,'BUTIK'); slinga(x,97,94,p); markis(x,108,94,'#158daf');
      fonster(x+8,126,44,20,p); if (p) { r('#c8102e',x+14,136,10,10); r('#2e7d32',x+32,134,10,12); } dorr(x+64,p);
    }
    function kontor(x, p) {
      hus(x,30,86,'#c9d3da'); snotak(x,30,86); skylt(x+14,38,58,'KONTOR'); slinga(x,55,86,p);
      for (var j = 0; j < 3; j++) for (var i = 0; i < 3; i++) fonster(x+10+i*26,66+j*22,14,11,p && (i+j*2)%7 !== 5);
      dorr(x+33,p);
    }
    // Husen sprids jämnt över bredden. På smala skärmar förminskas hela gatan.
    function bild(x, W, tomtX, t) {
      a = x; tid = t;
      var k = Math.min(1, W / 580), bredd = W / k;
      var B = [104, 132, 94, 86, 104], luft = (bredd - 520) / 6, plats = [], px = luft;
      for (var i = 0; i < 5; i++) { plats.push(Math.round(px)); px += B[i] + luft; }
      x.save(); x.translate(0, SCEN.hojd * (1 - k)); x.scale(k, k);
      var tand = plats.map(function (p, i) { return tomtX === null || tomtX + 18 > p + B[i] / 2; });
      bageri(plats[0], tand[0], 'BAGERI'); verkstad(plats[1], tand[1]); butik(plats[2], tand[2]);
      kontor(plats[3], tand[3]); bageri(plats[4], tand[4], 'FILIAL');
      if (tomtX !== null) x.drawImage(t % 8 < 4 ? GB : GA, tomtX, M + 3 - GA.height);
      x.restore();
      return bredd;
    }
    var SCEN = {
      hojd: 157, mark: M, kvar: true, nollstall: function () {},
      rita: function (x, t, W) { var tomtX = -40 + t * 3.2; return tomtX < bild(x, W, tomtX, t) + 20; },
      stilla: function (x, W) { bild(x, W, null, 0); }
    };
    return SCEN;
  }

  // ---- Tomte lokala ekonomier (ersätter \"bil\"): säljer nallar i ett stånd - en nisse
  // betalar, får en nalle och går ur bild. ----
  function byggScenLokalaEkonomier() {
    var PAL = { R:'#c8102e', W:'#ffffff', S:'#f1c9a5', K:'#2b2b2b', B:'#5a3a1e', N:'#424242', Y:'#ffd378', D:'#158daf',
               H:'#8edded', E:'#e8641e', A:'#d5dbdf', G:'#2e7d32', L:'#1b5e20', P:'#f8aab6', C:'#4a5568', J:'#2d3544',
               M:'#1f2f5a', F:'#aab4bb', Q:'#8a5a2e' };
    function spr(g, s) {
      s = s || 4;
      var h = g.length, w = Math.max.apply(null, g.map(function (r) { return r.length; }));
      var c = document.createElement('canvas'); c.width = (w + 2) * s; c.height = (h + 2) * s;
      var q = c.getContext('2d');
      function f(r, i) { return r >= 0 && r < h && !!PAL[g[r].charAt(i)]; }
      for (var r = -1; r <= h; r++) for (var i = -1; i <= w; i++) {
        if (f(r, i)) q.fillStyle = PAL[g[r].charAt(i)];
        else if (f(r - 1, i) || f(r + 1, i) || f(r, i - 1) || f(r, i + 1)) q.fillStyle = '#424242';
        else continue;
        q.fillRect((i + 1) * s, (r + 1) * s, s, s);
      }
      return c;
    }
    function ruta(x, farg, a, b, w, h) { x.fillStyle = farg; x.fillRect(a, b, w, h); }

    PAL.U = '#a0693a'; PAL.C = '#f1d9b5';             // nallens päls och nos
    var TOM = spr(['...RRRR...','..RRRRRR..','.RRRRRRRRW','.WWWWWWWW.','.WSSSSSSW.','.WSKSSKSW.','.WWWSSWWW.','.WWWWWWWW.','..WWWWWW..','.RRWWWWRR.','RRRRRRRRRR','SNNNYYNNNS','..RRRRRR..','..RR..RR..','.BBB..BBB.']);
    var NIS = spr(['....Y..','..GG...','.GGGG..','.LLLLL.','SSKSKSS','.PSSSP.','GGGLGGG','SKKYKKS','.GGGGG.','.BB.BB.']);
    var NALLE = spr(['UU.....UU','UCUUUUUCU','.UUUUUUU.','.UKUUUKU.','.UUCKCUU.','..UCCCU..','..RRRRR..','UUUCCCUUU','..UCCCU..','.UUU.UUU.'], 3);
    var MYNT = spr(['.YY.','YYYY','YYYY','.YY.'], 3);
    var M = 132;
    function bild(x, t) {
      var r = function (f, a, b, w, h) { ruta(x, f, a, b, w, h); };
      function andel(a, b) { return Math.min(1, Math.max(0, (t - a) / (b - a))); }
      // En sak som flyger i en båge mellan två punkter
      function flyg(img, u, x0, y0, x1, y1) {
        if (u > 0 && u < 1) x.drawImage(img, x0 + (x1 - x0) * u - img.width / 2, y0 + (y1 - y0) * u - Math.sin(u * Math.PI) * 36);
      }
      r('#5a3a1e',170,34,6,M-34); r('#5a3a1e',344,34,6,M-34); r('#424242',162,22,196,20);
      for (var i = 0; i < 15; i++) { var c = i % 2 ? '#ffffff' : '#c8102e'; r(c,165+i*12.6,25,13,14); r(c,168+i*12.6,39,7,6); }
      x.drawImage(TOM, 236, M + 4 - TOM.height);
      r('#424242',166,M-22,188,8); r('#8a5a2e',169,M-20,182,4); r('#424242',176,M-14,8,14); r('#424242',336,M-14,8,14);
      var y = M - 19 - NALLE.height;
      x.drawImage(NALLE, 174, y); x.drawImage(NALLE, 208, y); if (t < 88) x.drawImage(NALLE, 308, y);
      var nx;
      if (t < 60) nx = 700 - andel(0, 60) * 340; else if (t < 115) nx = 360; else nx = 360 + (t - 115) * 4;
      var hopp = (t < 60 || t >= 115) && t % 8 < 4 ? 4 : 0;
      x.drawImage(NIS, nx, M + 4 - NIS.height - hopp);
      flyg(MYNT, andel(68, 86), 366, 100, 272, 108); flyg(NALLE, andel(88, 108), 324, y + 18, 366, 104);
      if (t >= 108) x.drawImage(NALLE, nx - 20, M - 46 - hopp);
      return nx;
    }
    return {
      hojd: 136, mark: M, kvar: false, nollstall: function () {},
      rita: function (x, t, W) { return bild(x, t) < W + 40; },
      stilla: function (x) { bild(x, 78); }
    };
  }

  // ---- Tomte BRP+ (ersätter \"raket\"): bär ett plustecken till raketen, sätter fast det,
  // kliver in och flyger iväg. ----
  function byggScenBrpPlus() {
    var PAL = { R:'#c8102e', W:'#ffffff', S:'#f1c9a5', K:'#2b2b2b', B:'#5a3a1e', N:'#424242', Y:'#ffd378', D:'#158daf',
               H:'#8edded', E:'#e8641e', A:'#d5dbdf', G:'#2e7d32', L:'#1b5e20', P:'#f8aab6', C:'#4a5568', J:'#2d3544',
               M:'#1f2f5a', F:'#aab4bb', Q:'#8a5a2e' };
    function spr(g, s) {
      s = s || 4;
      var h = g.length, w = Math.max.apply(null, g.map(function (r) { return r.length; }));
      var c = document.createElement('canvas'); c.width = (w + 2) * s; c.height = (h + 2) * s;
      var q = c.getContext('2d');
      function f(r, i) { return r >= 0 && r < h && !!PAL[g[r].charAt(i)]; }
      for (var r = -1; r <= h; r++) for (var i = -1; i <= w; i++) {
        if (f(r, i)) q.fillStyle = PAL[g[r].charAt(i)];
        else if (f(r - 1, i) || f(r + 1, i) || f(r, i - 1) || f(r, i + 1)) q.fillStyle = '#424242';
        else continue;
        q.fillRect((i + 1) * s, (r + 1) * s, s, s);
      }
      return c;
    }
    function ruta(x, farg, a, b, w, h) { x.fillStyle = farg; x.fillRect(a, b, w, h); }

    var HUV = ['..RRRR....','.RRRRRR...','WRRRRRRR..','.WWWWWWWW.','.WWSSSSS..','.WWSSSKSS.','.WWWWWWWW.','..WWWWWWW.','...WWWWW..'];
    var T = HUV.concat(['.RRRRRRR..','RRRRRRRR..','RRRRRRRRRS','NNNNNNYN..','.RRRRRRR..']);
    var BEN_A = ['.RR...RR..','RR.....RR.','BB.....BBB'], BEN_B = ['...RRR....','...RRR....','...BBBB...'];
    var GA = spr(T.concat(BEN_A)), GB = spr(T.concat(BEN_B));
    var U = T.slice(); U[11] = 'RRRRRRRR..';          // utan framsträckt hand, armen ritas runt plustecknet
    var BA = spr(U.concat(BEN_A)), BB = spr(U.concat(BEN_B));
    var ANS = spr(['..RRRR..','.RRRRRRW','.WWWWWW.','.SKSSKS.','.WWSSWW.','.WWWWWW.'], 3);
    var GRA = '#eef1f4', ROD = '#c8102e', M = 140;
    function bild(x, t) {
      var r = function (f, a, b, w, h) { ruta(x, f, a, b, w, h); };
      function plus(cx, cy, blink) {
        cx = Math.round(cx); cy = Math.round(cy);
        r('#424242',cx-16,cy-8,32,16); r('#424242',cx-8,cy-16,16,32);
        var f = blink ? '#7ed957' : '#2e7d32'; r(f,cx-13,cy-5,26,10); r(f,cx-5,cy-13,10,26);
      }
      function raket(px, y, eld, fonster, harPlus) {
        var i;
        if (eld) { var f = t % 6 < 3 ? 34 : 52; r('#e8741e',px-f,y+17,f,24); r('#ffd378',px-f*0.6,y+23,f*0.6,12); }
        for (i = 0; i < 24; i += 4) {
          r('#424242',px-2+i,y-22+i,28,6); r(ROD,px+i,y-20+i,24,4);
          r('#424242',px-2+i,y+72-i,28,6); r(ROD,px+i,y+74-i,24,4);
        }
        r('#424242',px,y,178,58); r(GRA,px+4,y+4,170,50);
        for (i = 0; i < 40; i += 4) { var h = 58 - i*1.3; r('#424242',px+178+i,y+29-h/2-2,6,h+4); r(ROD,px+178+i,y+29-h/2,4,h); }
        x.fillStyle = '#424242'; x.font = 'bold 30px monospace'; x.textAlign = 'left'; x.fillText('BRP', px+12, y+40);
        r('#424242',px+134,y+11,38,36); r('#8edded',px+138,y+15,30,28);
        if (fonster) { x.save(); x.beginPath(); x.rect(px+138,y+15,30,28); x.clip(); x.drawImage(ANS,px+138,y+18); x.restore(); }
        if (harPlus) { var s = t - 75; plus(px+92, y+29, s < 12 && s % 4 < 2); }
      }
      var lyft = Math.min(1, Math.max(0, (t-125)/30)) * 34, fart = t > 140 ? Math.pow(t-140, 2) * 0.12 : 0;
      var rx = 240 + fart, ry = M - 72 - lyft + (t > 110 && t < 125 ? (t % 2 ? 2 : -2) : 0);
      r('#424242',264,M-16,10,16); r('#424242',384,M-16,10,16);
      raket(rx, ry, t > 110, t >= 100, t >= 75);
      if (t < 95) {
        var sx = -50 + Math.min(t, 55)/55 * 226, gar = t < 55 || t >= 80, bar = t < 58;
        if (t >= 80) sx = 176 + (t-80) * 6;
        var steg = gar && t % 8 < 4;
        x.drawImage(bar ? (steg ? BB : BA) : (steg ? GB : GA), sx, M + 4 - GA.height);
        if (bar) {
          plus(sx+50, M-24);
          r('#424242',sx+18,M-19,34,13); r(ROD,sx+21,M-16,24,7); r('#f1c9a5',sx+45,M-16,5,7);
        } else if (t < 75) { var v = (t-58)/17; plus(sx+50 + (332-sx-50)*v, M-24 - 19*v); }
      }
      return rx - 60;
    }
    return {
      hojd: 146, mark: M, kvar: false, nollstall: function () {},
      rita: function (x, t, W) { return bild(x, t) < W; },
      stilla: function (x) { bild(x, 105); }
    };
  }

  var SCENFN = {
    gang_knyte: byggScenBarnvagn, gang_bok: byggScenStudenten, gang_portfolj: byggScenPortfolj,
    gang_pepparkakshus: byggScenPepparkakshus, gang_lykta: byggScenFicklampa,
    gang_sack: byggScenPengasack, buss: byggScenKollektivtrafik,
    gang_platta: byggScenDigital, bil: byggScenLokalaEkonomier, raket: byggScenBrpPlus,
    foretag: byggScenForetag
  };

  // Dispatchar till en scenfigur (eget förlopp) om figuren har en, annars den vanliga
  // gångcykel-/fordonsmotorn.
  function visaFigur() {
    var byggScen = SCENFN[INST.figur];
    if (byggScen) { korScen(byggScen()); } else { figurVandrar(); }
  }

  function skapaKnapp() {
    var b = document.createElement('button'); b.id = 'jul-knapp'; b.type = 'button';
    function text() { b.textContent = document.body.classList.contains('jul-pa') ? 'Julspecial: på' : 'Julspecial: av'; }
    b.addEventListener('click', function () {
      var pa = !document.body.classList.contains('jul-pa');
      document.body.classList.toggle('jul-pa', pa); spara(pa ? '0' : '1'); text();
    });
    document.body.appendChild(b); text();
  }

  function snow() {
    if (!INST.snoflingor || minskaRorelse) return;
    var c = document.createElement('canvas'); c.id = 'jul-sno'; document.body.appendChild(c);
    var x = c.getContext('2d'), flingor = [], farger = ['#ffffff', '#b6f0fd', '#8edded', '#ffffff'];
    function storlek() { c.width = window.innerWidth; c.height = window.innerHeight; }
    storlek(); window.addEventListener('resize', storlek);
    for (var i = 0; i < INST.snoflingor; i++) flingor.push({
      x: Math.random() * c.width, y: Math.random() * c.height, s: 2 + Math.floor(Math.random() * 3) * 1.5,
      v: 0.4 + Math.random() * 0.9, f: Math.random() * 6.28, k: farger[i % farger.length] });
    function steg() {
      if (document.body.classList.contains('jul-pa') && !document.hidden) {
        x.clearRect(0, 0, c.width, c.height);
        flingor.forEach(function (f) {
          f.y += f.v; f.f += 0.02; f.x += Math.sin(f.f) * 0.4;
          if (f.y > c.height) { f.y = -4; f.x = Math.random() * c.width; }
          x.fillStyle = f.k; x.globalAlpha = 0.85;
          x.fillRect(Math.round(f.x), Math.round(f.y), f.s, f.s);
          x.strokeStyle = 'rgba(21,141,175,.35)'; x.lineWidth = 1; x.strokeRect(Math.round(f.x) + .5, Math.round(f.y) + .5, f.s, f.s);
        });
        x.globalAlpha = 1;
      }
      requestAnimationFrame(steg);
    }
    requestAnimationFrame(steg);
  }

  // Figuren passerar förbi åt höger med jämna mellanrum: ibland i lugn takt, ibland i rask fart.
  // Har figuren ett eget huvud-lager tittar den då och då mot betraktaren eller bakåt över axeln.
  function figurVandrar() {
    var data = byggFigur(INST.figur);
    var br = data.br, hj = data.hj;

    var yttre = document.createElement('div'); yttre.className = 'jul-tomte';
    var inre = document.createElement('div'); inre.className = 'jul-tomte-i';
    inre.style.width = br + 'px'; inre.style.height = hj + 'px';
    inre.style.backgroundImage = 'url(' + data.blad.toDataURL() + ')';
    inre.style.backgroundSize = (br * data.antal) + 'px ' + hj + 'px';

    var hu = null;
    if (data.huvud) {
      hu = document.createElement('div'); hu.className = 'jul-huvud';
      hu.style.left = (data.huvudX * 4) + 'px'; hu.style.top = '0px';
      hu.style.width = data.huvud.br + 'px'; hu.style.height = data.huvud.hj + 'px';
      hu.style.backgroundImage = 'url(' + data.huvud.blad.toDataURL() + ')';
      hu.style.backgroundSize = (data.huvud.br * 3) + 'px ' + data.huvud.hj + 'px';
      inre.appendChild(hu);
    }
    yttre.appendChild(inre); document.body.appendChild(yttre);
    function ruta(i) { inre.style.backgroundPosition = (-i * br) + 'px 0'; }
    function huvud(riktning) { if (hu) hu.style.backgroundPosition = (-riktning * data.huvud.br) + 'px 0'; }
    ruta(0); huvud(0);

    if (minskaRorelse || !yttre.animate) return;   // stillastående figur om rörelse är avstängd

    var timer = null, huvudTimer = null, pausTimer = null, anim = null;
    function vridHuvud() {
      if (!hu) return;
      huvud(Math.random() < 0.6 ? 1 : 2);
      huvudTimer = setTimeout(function () {
        huvud(0);
        huvudTimer = setTimeout(vridHuvud, 2500 + Math.random() * 4500);
      }, 1100 + Math.random() * 900);
    }
    function passage() {
      var slump = Math.random(), tempo, tid;
      if (slump < 0.5) { tempo = 120; tid = 26000; }
      else if (slump < 0.8) { tempo = 160; tid = 36000; }
      else { tempo = 80; tid = 16000; }
      var i = 0;
      clearInterval(timer); clearTimeout(huvudTimer);
      timer = setInterval(function () { i = (i + 1) % data.antal; ruta(i); }, tempo);
      ruta(0); huvud(0);
      if (hu) huvudTimer = setTimeout(vridHuvud, 1500 + Math.random() * 2500);
      anim = yttre.animate([{ transform: 'translateX(' + (-br) + 'px)' }, { transform: 'translateX(' + (window.innerWidth + 10) + 'px)' }],
                           { duration: tid, easing: 'linear', fill: 'forwards' });
      anim.onfinish = function () {
        clearInterval(timer); clearTimeout(huvudTimer); ruta(0); huvud(0);
        yttre.style.visibility = 'hidden';
        pausTimer = setTimeout(function () { yttre.style.visibility = ''; passage(); }, 15000 + Math.random() * 25000);
      };
    }
    function stoppa() {
      if (anim) { anim.onfinish = null; anim.cancel(); anim = null; }
      clearInterval(timer); clearTimeout(huvudTimer); clearTimeout(pausTimer);
      yttre.style.visibility = 'hidden'; ruta(0); huvud(0);
    }
    function starta(fordrojning) {
      stoppa();
      pausTimer = setTimeout(function () { yttre.style.visibility = ''; passage(); }, fordrojning);
    }
    var varPa = document.body.classList.contains('jul-pa');
    new MutationObserver(function () {
      var nuPa = document.body.classList.contains('jul-pa');
      if (nuPa === varPa) return;
      varPa = nuPa;
      if (nuPa) starta(1000); else stoppa();
    }).observe(document.body, { attributes: true, attributeFilter: ['class'] });
    if (varPa) starta(2000); else stoppa();
  }

  function ljusslinga() {
    var hu = document.querySelector('.rd-header'); if (!hu) return;
    if (getComputedStyle(hu).position === 'static') hu.style.position = 'relative';
    var g = document.createElement('div'); g.className = 'jul-ljus'; hu.appendChild(g);
    var farger = INST.ljusFarger;
    function fyll() {
      g.innerHTML = ''; var n = Math.max(8, Math.floor(hu.clientWidth / 34));
      for (var i = 0; i < n; i++) {
        var l = document.createElement('i'); l.style.left = ((i + 0.5) * 100 / n) + '%';
        l.style.top = (i % 2 ? 1 : 3) + 'px'; l.style.background = farger[i % farger.length];
        l.style.animationDelay = ((i % 5) * 0.3) + 's'; g.appendChild(l);
      }
    }
    fyll(); window.addEventListener('resize', fyll);
  }

  function luva() {
    var t = document.querySelector('.rd-header__title'); if (!t) return;
    var s = 5, c = rita(LUVA, s), e = document.createElement('span'); e.className = 'jul-luva';
    e.style.width = c.width + 'px'; e.style.height = c.height + 'px'; e.style.backgroundImage = 'url(' + c.toDataURL() + ')';
    t.insertBefore(e, t.firstChild);
  }

  function granIFoten() {
    if (!INST.gran) return;
    var f = document.querySelector('.rd-footer'); if (!f) return;
    if (getComputedStyle(f).position === 'static') f.style.position = 'relative';
    var s = 5, c = granMedPrickar(s), e = document.createElement('div'); e.className = 'jul-gran';
    e.style.width = c.width + 'px'; e.style.height = c.height + 'px'; e.style.backgroundImage = 'url(' + c.toDataURL() + ')';
    f.appendChild(e);
  }

  // Liten julnotis nere till vänster efter 15 s: att man kan slå av julkänslan med knappen. Visas en gång per
  // webbläsarsession och försvinner av sig själv efter 14 s (eller när man stänger den eller slår av julen).
  function notis() {
    var SETT = 'julspecial_notis_sett';
    try { if (sessionStorage.getItem(SETT) === '1') return; } catch (e) {}
    setTimeout(function () {
      if (!document.body.classList.contains('jul-pa')) return;
      var n = document.createElement('div'); n.id = 'jul-notis'; n.setAttribute('role', 'status'); n.setAttribute('aria-live', 'polite');
      n.innerHTML = '<b>God jul!</b> Vill du lämna julstämningen? Slå av den med knappen <b>Julspecial</b> här nere.';
      var x = document.createElement('button'); x.type = 'button'; x.setAttribute('aria-label', 'Stäng notisen'); x.textContent = '×';
      function stang() { n.classList.remove('jul-syns'); setTimeout(function () { if (n.parentNode) n.parentNode.removeChild(n); }, 600); }
      x.addEventListener('click', stang); n.appendChild(x); document.body.appendChild(n);
      document.getElementById('jul-knapp').addEventListener('click', stang);
      requestAnimationFrame(function () { n.classList.add('jul-syns'); });
      setTimeout(stang, 14000);
      try { sessionStorage.setItem(SETT, '1'); } catch (e) {}
    }, 15000);
  }

  // Renderar EN stillbild av figuren till en dedikerad, exakt anpassad canvas
  // (id=rd-forhandsgranskning) istället för att starta julpyntet - bara till för
  // sasongspynt_generera_forhandsgranskning(), aldrig den riktiga sidan.
  function visaForhandsgranskning() {
    var byggScen = SCENFN[INST.figur];
    var c = document.createElement('canvas');
    c.id = 'rd-forhandsgranskning';
    if (byggScen) {
      // Scenfigur: ingen fast sprite-storlek - en bred canvas (beskärs till innehållet
      // i efterhand på R-sidan) och scenens egen stillbild (samma som visas vid
      // minska rörelse).
      var scen = byggScen();
      c.width = 480; c.height = scen.hojd;
      document.body.appendChild(c);
      if (scen.stilla) scen.stilla(c.getContext('2d'), c.width);
    } else {
      // Vanlig figur: canvasen är exakt en sprite-ruta stor, så ingen beskärning behövs -
      // bara den första bildrutan (stillastående, huvudet rakt fram).
      var data = byggFigur(INST.figur);
      c.width = data.br; c.height = data.hj;
      document.body.appendChild(c);
      c.getContext('2d').drawImage(data.blad, 0, 0, data.br, data.hj, 0, 0, data.br, data.hj);
    }
  }

  function start() {
    if (INST.forhandsgranskning) { visaForhandsgranskning(); return; }
    var sparat = lasa();
    document.body.classList.toggle('jul-pa', sparat === null ? !!INST.startarPa : sparat === '0');
    function sakert(namn, f) { try { f(); } catch (e) { if (window.console) console.warn('julspecial: ' + namn + ' misslyckades', e); } }
    sakert('knapp', skapaKnapp); sakert('snö', snow); sakert('figur', visaFigur);
    if (INST.ljusslinga) sakert('ljusslinga', ljusslinga);
    sakert('luva', luva); sakert('gran', granIFoten); sakert('notis', notis);
  }
  if (document.readyState === 'loading') document.addEventListener('DOMContentLoaded', start); else start();
})();
")

  htmltools::tagList(
    htmltools::tags$style(htmltools::HTML(css)),
    htmltools::tags$script(htmltools::HTML(js))
  )
}
