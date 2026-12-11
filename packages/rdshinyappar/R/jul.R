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
#' @param figur Vilken karaktär som vandrar/kör förbi. En av `"cykel"`
#'   (cyklande tomte, som i Cykelpotential), `"buss"`, `"lastbil"`, `"bil"`,
#'   `"raket"`, eller en gående tomte med en rekvisita:
#'   `"gang_knyte"` (en bebis inslagen i en filt), `"gang_sack"` (gåvosäck),
#'   `"gang_lykta"` (blinkande lykta - bra till poliskopplade appar),
#'   `"gang_portfolj"`, `"gang_bok"`, `"gang_platta"` (med wifi-symbol),
#'   `"gang_pepparkakshus"` eller `"gang_ingen"` (bara tomten, ingen
#'   rekvisita).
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
#' @return UI-taggar (CSS + JavaScript) att lägga in i `fluidPage(...)`.
#' @export
julspecial <- function(figur = "cykel",
                       ljus_farger = c("#c8102e", "#ffd378", "#8edded", "#54b798", "#f8aab6"),
                       aktiv = jul_period(),
                       snoflingor = 70,
                       ljusslinga = TRUE,
                       gran = TRUE,
                       startar_pa = FALSE) {
  if (!isTRUE(aktiv)) return(NULL)

  giltiga_figurer <- c("cykel", "buss", "lastbil", "bil", "raket",
                       "gang_knyte", "gang_sack", "gang_lykta", "gang_portfolj",
                       "gang_bok", "gang_platta", "gang_pepparkakshus", "gang_ingen")
  figur <- match.arg(figur, giltiga_figurer)

  inst <- sprintf(
    "{figur: %s, snoflingor: %d, ljusslinga: %s, gran: %s, startarPa: %s, ljusFarger: %s}",
    jsonlite::toJSON(figur, auto_unbox = TRUE), as.integer(snoflingor), tolower(isTRUE(ljusslinga)),
    tolower(isTRUE(gran)), tolower(isTRUE(startar_pa)), jsonlite::toJSON(ljus_farger)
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
  function propKnyte(g, fas, BR, HJ) {   // en bebis inslagen i en filt, buren i famnen
    stampla(g, [
      '....WW....', '...WWWW...', '..PPPPPP..', '.PPPPPPPP.', '.PPSSSSPP.',
      '.PPSKSKPP.', '..PPPPPP..', '...PPPP...', '....PP....'
    ], 20, 2, BR, HJ);
    dragLinje(g, 14, 10, 20, 10, 'R', 2, BR, HJ);
  }
  function propSack(g, fas, BR, HJ) {   // gåvosäck på ryggen med ett guldglimt
    stampla(g, ['.MMMMM..','MMMMMMM.','MMMMMMMM','MMMMMMMM','.MMMMMMM','..MMMMM.'], 3, 4, BR, HJ);
    sattPx(g, 6, 6, 'J', BR, HJ); sattPx(g, 7, 7, 'J', BR, HJ);
    dragLinje(g, 8, 9, 12, 8, 'N', 0, BR, HJ);
  }
  function propLykta(g, fas, BR, HJ) {   // lykta som blinkar blått/rött
    var blink = (Math.floor(fas * 8) % 2 === 0) ? 'R' : 'D';
    fyllRad(g, 9, 20, 21, 'N', BR, HJ);
    sattPx(g, 20, 8, blink, BR, HJ); sattPx(g, 21, 8, blink, BR, HJ);
    dragLinje(g, 14, 10, 20, 10, 'R', 2, BR, HJ);
  }
  function propPortfolj(g, fas, BR, HJ) {   // portfölj i handen
    fyllRad(g, 10, 19, 24, 'N', BR, HJ);
    fyllRad(g, 11, 19, 24, 'N', BR, HJ);
    fyllRad(g, 12, 19, 24, 'N', BR, HJ);
    sattPx(g, 21, 9, 'J', BR, HJ); sattPx(g, 22, 9, 'J', BR, HJ);
    dragLinje(g, 14, 10, 20, 11, 'R', 1, BR, HJ);
  }
  function propBok(g, fas, BR, HJ) {   // bok + hoprullat betygsdokument
    fyllRad(g, 9, 19, 24, 'D', BR, HJ);
    fyllRad(g, 10, 19, 24, 'W', BR, HJ);
    sattPx(g, 21, 10, 'K', BR, HJ); sattPx(g, 22, 10, 'K', BR, HJ);
    fyllRad(g, 8, 25, 26, 'A', BR, HJ);
    dragLinje(g, 14, 10, 19, 10, 'R', 1, BR, HJ);
  }
  function propPlatta(g, fas, BR, HJ) {   // pekplatta med blinkande wifi-symbol
    fyllRad(g, 8, 19, 24, 'N', BR, HJ);
    fyllRad(g, 9, 20, 23, 'H', BR, HJ);
    fyllRad(g, 10, 20, 23, 'H', BR, HJ);
    var fas8 = Math.floor(fas * 8) % 4;
    if (fas8 < 3) sattPx(g, 21, 3, 'H', BR, HJ);
    if (fas8 < 2) { sattPx(g, 20, 4, 'H', BR, HJ); sattPx(g, 22, 4, 'H', BR, HJ); }
    if (fas8 < 1) { sattPx(g, 19, 5, 'H', BR, HJ); sattPx(g, 23, 5, 'H', BR, HJ); }
    dragLinje(g, 14, 10, 19, 9, 'R', 1, BR, HJ);
  }
  function propPepparkakshus(g, fas, BR, HJ) {   // pepparkakshus i famnen
    fyllRad(g, 7, 20, 23, 'R', BR, HJ);
    sattPx(g, 19, 7, 'R', BR, HJ); sattPx(g, 24, 7, 'R', BR, HJ);
    fyllRad(g, 8, 19, 24, 'M', BR, HJ); fyllRad(g, 9, 19, 24, 'M', BR, HJ); fyllRad(g, 10, 19, 24, 'M', BR, HJ);
    sattPx(g, 20, 9, 'W', BR, HJ); sattPx(g, 22, 8, 'W', BR, HJ); sattPx(g, 23, 9, 'W', BR, HJ);
    dragLinje(g, 14, 10, 19, 10, 'R', 1, BR, HJ);
  }
  var PROPFN = { knyte: propKnyte, sack: propSack, lykta: propLykta, portfolj: propPortfolj,
                bok: propBok, platta: propPlatta, pepparkakshus: propPepparkakshus, ingen: null };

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
  function byggBuss() {
    var BR = 40, HJ = 24, skala = 4;
    return byggFordon(function (g) {
      fyllRad(g, 6, 3, 36, 'O', BR, HJ);
      for (var y = 7; y <= 14; y++) fyllRad(g, y, 3, 36, 'Y', BR, HJ);
      fyllRad(g, 15, 3, 36, 'N', BR, HJ);
      [8, 16, 24, 32].forEach(function (x) { for (var yy = 8; yy <= 12; yy++) fyllRad(g, yy, x, x + 4, 'H', BR, HJ); });
      sattPx(g, 35, 13, 'Y', BR, HJ); sattPx(g, 36, 13, 'Y', BR, HJ);
      stampla(g, ['..RRR..', '.RRRRR.', 'WWWWWWW'], 27, 2, BR, HJ);
    }, BR, HJ, [[10, 17, 4], [29, 17, 4]], skala);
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
  function byggBil() {
    var BR = 32, HJ = 20, skala = 4;
    return byggFordon(function (g) {
      fyllRad(g, 7, 6, 24, 'D', BR, HJ);
      for (var y = 8; y <= 12; y++) fyllRad(g, y, 3, 27, 'D', BR, HJ);
      fyllRad(g, 8, 9, 20, 'H', BR, HJ);
      sattPx(g, 25, 11, 'Y', BR, HJ); sattPx(g, 26, 11, 'Y', BR, HJ);
      fyllRad(g, 5, 13, 18, 'R', BR, HJ);
      sattPx(g, 14, 4, 'R', BR, HJ); sattPx(g, 17, 4, 'R', BR, HJ);
      sattPx(g, 15, 5, 'W', BR, HJ); sattPx(g, 16, 5, 'W', BR, HJ);
      stampla(g, ['..RRR..', '.RRRRR.', 'WWWWWWW'], 10, 4, BR, HJ);
    }, BR, HJ, [[9, 15, 3], [23, 15, 3]], skala);
  }
  function byggRaket() {
    var BR = 26, HJ = 26, skala = 4;
    var rutor = [];
    for (var f = 0; f < 8; f++) {
      var g = nyttRutnat(BR, HJ);
      fyllRad(g, 6, 11, 16, 'P', BR, HJ);
      for (var y = 7; y <= 15; y++) fyllRad(g, y, 10, 17, 'P', BR, HJ);
      fyllRad(g, 16, 8, 19, 'F', BR, HJ);
      fyllRad(g, 10, 12, 15, 'H', BR, HJ); fyllRad(g, 11, 12, 15, 'H', BR, HJ);
      stampla(g, ['..RRR..', '.RRRRR.', 'WWWWWWW'], 10, 2, BR, HJ);
      var flamfarg = (f % 2 === 0) ? 'Y' : 'R';
      fyllRad(g, 17, 11, 16, flamfarg, BR, HJ);
      fyllRad(g, 18, 12, 15, flamfarg, BR, HJ);
      if (f % 2 === 0) fyllRad(g, 19, 13, 14, 'Y', BR, HJ);
      rutor.push(rita(g.map(function (r) { return r.join(''); }), skala, false));
    }
    var br = rutor[0].width, hj = rutor[0].height;
    var blad = document.createElement('canvas'); blad.width = br * rutor.length; blad.height = hj;
    var x = blad.getContext('2d'); rutor.forEach(function (c, i) { x.drawImage(c, i * br, 0); });
    return { blad: blad, br: br, hj: hj, antal: rutor.length, huvud: null };
  }

  function byggFigur(namn) {
    if (namn === 'cykel') return byggCykel();
    if (namn === 'buss') return byggBuss();
    if (namn === 'lastbil') return byggLastbil();
    if (namn === 'bil') return byggBil();
    if (namn === 'raket') return byggRaket();
    var rekvisita = namn.replace(/^gang_/, '');
    return byggGangare(PROPFN[rekvisita] || null, 16);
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

  function start() {
    var sparat = lasa();
    document.body.classList.toggle('jul-pa', sparat === null ? !!INST.startarPa : sparat === '0');
    function sakert(namn, f) { try { f(); } catch (e) { if (window.console) console.warn('julspecial: ' + namn + ' misslyckades', e); } }
    sakert('knapp', skapaKnapp); sakert('snö', snow); sakert('figur', figurVandrar);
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
