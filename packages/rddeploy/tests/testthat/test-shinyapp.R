test_that("shinyapp_config validerar och sätter defaults", {
  cfg <- shinyapp_config("minapp", github_org = "Region-Dalarna",
                         grundsokvag = "/tmp/gh")
  expect_s3_class(cfg, "rddeploy_shinyapp_config")
  expect_equal(cfg$github_repo, "minapp")
  expect_equal(cfg$target, "publik")
  expect_true(cfg$telemetri)
  expect_equal(cfg$sokvag_proj, "/tmp/gh/minapp")

  expect_error(shinyapp_config("bad namn"), "bokstäver")
  expect_error(shinyapp_config(""), "måste anges")
})

test_that("intern_scaffold_struktur skapar rätt mappar", {
  tmp <- withr::local_tempdir()
  sokvag <- file.path(tmp, "app1")

  intern_scaffold_struktur(sokvag, fork = FALSE)
  expect_true(dir.exists(file.path(sokvag, "www", "fonts")))
  expect_true(dir.exists(file.path(sokvag, "R")))
  expect_true(file.exists(file.path(sokvag, "R", ".gitkeep")))
  expect_true(dir.exists(file.path(sokvag, ".github", "workflows")))

  sokvag2 <- file.path(tmp, "app2")
  intern_scaffold_struktur(sokvag2, fork = TRUE)
  expect_false(dir.exists(file.path(sokvag2, "www")))
  expect_true(dir.exists(file.path(sokvag2, ".github", "workflows")))
})

test_that("_dependencies.R listar alltid rdshinyappar, men shiny.telemetry bara med telemetri", {
  tmp <- withr::local_tempdir()
  for (t in c(TRUE, FALSE)) {
    d <- file.path(tmp, paste0("app_", t)); dir.create(file.path(d, "www"), recursive = TRUE)
    intern_scaffold_appfiler(d, shinyapp_config("app", grundsokvag = tmp, telemetri = t))
    dep <- readLines(file.path(d, "_dependencies.R"))
    expect_true(any(grepl("library(rdshinyappar)", dep, fixed = TRUE)))
    expect_equal(any(grepl("library(shiny.telemetry)", dep, fixed = TRUE)), t)
  }
})

test_that("ui.R anropar alltid sasongspynt(), oavsett telemetri", {
  tmp <- withr::local_tempdir()
  for (t in c(TRUE, FALSE)) {
    d <- file.path(tmp, paste0("app2_", t)); dir.create(file.path(d, "www"), recursive = TRUE)
    intern_scaffold_appfiler(d, shinyapp_config("app", grundsokvag = tmp, telemetri = t))
    ui <- readLines(file.path(d, "ui.R"))
    expect_true(any(grepl("sasongspynt(app_namn", ui, fixed = TRUE)))
  }
})

test_that("intern_pat_for_rdshinyappar avbryter med tydligt fel om token saknas", {
  testthat::local_mocked_bindings(rddeploy_pat = function(...) stop("ingen token"))
  expect_error(intern_pat_for_rdshinyappar(), "GitHub-token")
})

test_that("intern_scaffold_appfiler skriver appfiler med/utan telemetri", {
  tmp <- withr::local_tempdir()
  sokvag <- file.path(tmp, "app")
  intern_scaffold_struktur(sokvag)

  cfg_ja <- shinyapp_config("app", grundsokvag = tmp, telemetri = TRUE)
  intern_scaffold_appfiler(sokvag, cfg_ja)
  ui <- paste(readLines(file.path(sokvag, "ui.R")), collapse = "\n")
  expect_match(ui, "telemetri_ui", fixed = TRUE)
  expect_match(ui, "app", fixed = TRUE)

  cfg_nej <- shinyapp_config("app", grundsokvag = tmp, telemetri = FALSE)
  intern_scaffold_appfiler(sokvag, cfg_nej)
  server <- paste(readLines(file.path(sokvag, "server.R")), collapse = "\n")
  expect_no_match(server, "telemetri_server", fixed = TRUE)
})

test_that("intern_scaffold_meta skriver target i _publicering_till_server.yml", {
  tmp <- withr::local_tempdir()
  sokvag <- file.path(tmp, "app")
  intern_scaffold_struktur(sokvag)
  cfg <- shinyapp_config("app", grundsokvag = tmp, target = "intern")
  intern_scaffold_meta(sokvag, cfg)
  expect_equal(intern_shinyapp_las_target(sokvag), "intern")
  expect_true(file.exists(file.path(sokvag, "README.md")))
})

test_that("intern_byggverktyg_problem: bara när binärer saknas, och då fel vid saknad Rtools eller mellanslag", {
  # alla paket har binär: Rtools behövs inte, ens med mellanslag i sökvägen
  expect_null(intern_byggverktyg_problem("C:/Program Files/rtools45/usr/bin/make.exe", character(), windows = TRUE))
  # inte Windows
  expect_null(intern_byggverktyg_problem("", "systemfonts", windows = FALSE))

  expect_null(intern_byggverktyg_problem("C:/rtools45/usr/bin/make.exe", "systemfonts", windows = TRUE))
  expect_match(intern_byggverktyg_problem("C:/Program Files/rtools45/usr/bin/make.exe", c("gdtools", "systemfonts"), windows = TRUE),
               "gdtools, systemfonts.*mellanslag")
  expect_match(intern_byggverktyg_problem("C:\\Program Files\\rtools45\\usr\\bin\\make.exe", "systemfonts", windows = TRUE),
               "mellanslag")
  expect_match(intern_byggverktyg_problem("", "systemfonts", windows = TRUE), "Rtools hittas inte")
})

test_that("intern_scaffold_grundpaket tar med shiny.telemetry bara vid telemetri", {
  expect_true("shiny.telemetry" %in% intern_scaffold_grundpaket(TRUE))
  expect_false("shiny.telemetry" %in% intern_scaffold_grundpaket(FALSE))
})
