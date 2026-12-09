# Liten syntetisk sida i samma form som sajtens SvelteKit-data, inklusive
# funktionsomslaget (function(a){...}(Object.create(null))) och icke-ASCII.
js_sida <- paste0(
  '[null,{type:"data",data:{',
  'sweden:{yoy:(function(a){a["2019"]=5000.5;a["2020"]=4800;return a}(Object.create(null))),',
  'population:{"2019":10000000,"2020":10100000}},',
  'countylist:[',
  '{slug:"dalarna",code:"20",name:"Dalarnas län",nicename:"Dalarna",yoy:{"2019":5500,"2020":5300},population:{"2019":280000,"2020":281000}},',
  '{slug:"stockholm",code:"01",name:"Stockholms län",nicename:"Stockholm",yoy:{"2019":4500,"2020":4400},population:{"2019":2300000,"2020":2310000}}],',
  'munilist:[',
  '{code:"2080",name:"Falun",yoy:{"2019":5400,"2020":5200},population:{"2019":59000,"2020":59500}},',
  '{code:"2081",name:"Borlänge",yoy:{"2019":5600,"2020":5400},population:{"2019":51000,"2020":51500}}]',
  '}}]'
)

mocka_sida <- function() {
  tolkad <- rdhamtadata:::konsumtionskompassen_tolka_js(js_sida)
  # Övriga länssidor saknar kommuner i fixturen
  tom <- rdhamtadata:::konsumtionskompassen_tolka_js('[null,{type:"data",data:{munilist:[]}}]')
  testthat::local_mocked_bindings(
    konsumtionskompassen_sida_cachad = function(url) {
      if (grepl("/dalarna$", url)) tolkad else tom
    },
    .env = parent.frame()
  )
}

test_that("parsern tolkar objekt, arrayer, tal och funktionsomslag", {
  x <- konsumtionskompassen_tolka_js('{a:1,b:[2.5,"å",null,true],c:(function(p){p["2019"]=7;return p}(Object.create(null)))}')
  expect_equal(x$a, 1L)
  expect_equal(x$b[[1]], 2.5)
  expect_equal(x$b[[2]], "å")
  expect_null(x$b[[3]])
  expect_true(x$b[[4]])
  expect_equal(x$c[["2019"]], 7L)
})

test_that("parsern stoppar vid kod den inte känner igen", {
  expect_error(konsumtionskompassen_tolka_js('{a:fetch(1)}'), "Kunde inte tolka")
  expect_error(konsumtionskompassen_tolka_js('{a:1+2}'), "Kunde inte tolka")
  expect_error(konsumtionskompassen_tolka_js('{a:1'), "Kunde inte tolka")
})

test_that("riket, län och kommun hämtas med rätt kolumner", {
  mocka_sida()
  x <- hamta_konsumtionskompassen_data(visa_framsteg = FALSE)
  expect_named(x, c("niva", "regionkod", "region_namn", "ar", "kg_co2e_per_capita", "befolkning"))
  expect_setequal(unique(x$niva), c("land", "lan", "kommun"))
  expect_equal(x$kg_co2e_per_capita[x$regionkod == "00" & x$ar == 2019], 5000.5)
  expect_equal(x$befolkning[x$regionkod == "2080" & x$ar == 2020], 59500L)
})

test_that("region- och årsfilter fungerar, även med namn", {
  mocka_sida()
  x <- hamta_konsumtionskompassen_data(region = c("00", "2080"), ar = 2020, visa_framsteg = FALSE)
  expect_equal(sort(x$regionkod), c("00", "2080"))
  expect_true(all(x$ar == 2020L))

  expect_message(
    y <- hamta_konsumtionskompassen_data(region = "borlänge", visa_framsteg = FALSE),
    "namn"
  )
  expect_equal(unique(y$regionkod), "2081")

  z <- hamta_konsumtionskompassen_data(niva = "lan", ar = "9999", visa_framsteg = FALSE)
  expect_equal(nrow(z), 2L)
  expect_true(all(z$ar == 2020L))
})

test_that("region skickad som första argument ger tydligt fel", {
  expect_error(hamta_konsumtionskompassen_data(c("00", "20")), "niva")
})

test_that("viktat regionvärde viktar med befolkning", {
  mocka_sida()
  k <- hamta_konsumtionskompassen_data(niva = "kommun", ar = 2019, visa_framsteg = FALSE)
  v <- konsumtionskompassen_viktat_regionvarde(k)
  forvantat <- (5400 * 59000 + 5600 * 51000) / (59000 + 51000)
  expect_equal(v$kg_co2e_per_capita, forvantat)
  expect_equal(v$befolkning_total, 110000)
})
