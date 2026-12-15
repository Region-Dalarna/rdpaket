#' Lös en git-konflikt i ett lokalt repo
#'
#' Körs efter att t.ex. [github_commit_push()] eller en `git_pull()` har
#' stannat i en konflikt. Visar vilka filer som krockar och låter dig välja,
#' fil för fil, om du vill behålla din egen version, den inkommande, eller
#' avbryta helt. Löser ALDRIG en konflikt automatiskt utan att du bekräftar -
#' en tyst konfliktlösning riskerar att kasta bort någons arbete utan att det
#' märks.
#'
#' Finns `shiny`, `miniUI`, `diffr` och `DT` installerade och sessionen är
#' interaktiv visas en sida-vid-sida-diff per fil i ett gadget-fönster.
#' Saknas något av det faller funktionen tillbaka på enkla textfrågor i
#' konsolen.
#'
#' @param repo Reponamn.
#' @param grundsokvag Föräldermapp. Standard: [rddeploy-config] `gh_mapp`.
#' @param strategi `"fraga"` (standard, fil för fil - interaktivt eller via
#'   gadget), eller `"behall_lokalt"`/`"behall_inkommande"` för att göra samma
#'   val för ALLA konfliktfiler på en gång (t.ex. en ren `renv.lock`-krock
#'   där en sida ändå ska vinna rakt av).
#' @param commit_txt Commit-meddelande för den avslutande commiten. `NULL` =
#'   gits egna standardmeddelande för operationen (t.ex. en merge- eller
#'   revert-commit).
#' @param forhandsgranska Visa gadget-fönster (om tillgängligt) i stället för
#'   textfrågor i konsolen.
#'
#' @return Osynligt `TRUE` om konflikten löstes och committades, annars
#'   `FALSE` (inga konflikter fanns, eller du avbröt).
#' @export
github_los_konflikt <- function(repo,
                                grundsokvag = intern_gh_mapp(),
                                strategi = c("fraga", "behall_lokalt", "behall_inkommande"),
                                commit_txt = NULL,
                                forhandsgranska = TRUE) {
  strategi <- match.arg(strategi)
  repo_sokvag <- intern_shinyapp_repo_dir(repo, grundsokvag)

  konflikter <- gert::git_conflicts(repo = repo_sokvag)
  if (nrow(konflikter) == 0) {
    cli::cli_alert_info("Inga konflikter att lösa i {.val {repo}}.")
    return(invisible(FALSE))
  }

  cli::cli_h3("Konflikt i {.path {repo_sokvag}}")
  cli::cli_alert_warning("{nrow(konflikter)} fil(er) i konflikt: {.file {konflikter$our}}")

  gadget_mojlig <- forhandsgranska && interactive()
  gadget_ok <- gadget_mojlig && intern_gadget_tillganglig()
  if (gadget_mojlig && !gadget_ok) {
    cli::cli_alert_warning(c(
      "Gadget-fönstret kräver paketen {.pkg shiny}, {.pkg miniUI}, {.pkg diffr} ",
      "och {.pkg DT} - minst ett saknas, så frågar i konsolen istället."
    ))
  }

  for (fil in konflikter$our) {
    val <- strategi
    if (identical(val, "fraga")) {
      val <- if (gadget_ok) {
        intern_konflikt_gadget(repo_sokvag, fil)
      } else {
        intern_konflikt_fraga_konsol(repo_sokvag, fil)
      }
    }
    if (identical(val, "avbryt")) {
      intern_konflikt_avbryt(repo_sokvag)
      cli::cli_alert_info("Avbröt konflikten i {.val {repo}} - inget ändrat.")
      return(invisible(FALSE))
    }
    intern_konflikt_valj_sida(repo_sokvag, fil, val)
  }

  klart <- intern_konflikt_commit(repo_sokvag, commit_txt)
  if (!isTRUE(klart)) return(invisible(FALSE))
  cli::cli_alert_success("Konflikten i {.val {repo}} löst och committad.")
  invisible(TRUE)
}

# Checka ut "vår" eller "deras" sida av en konfliktfil och lägg till den.
intern_konflikt_valj_sida <- function(repo_sokvag, fil, val) {
  flagga <- if (identical(val, "behall_lokalt")) "--ours" else "--theirs"
  system2("git", c("-C", shQuote(repo_sokvag), "checkout", flagga, "--", shQuote(fil)))
  gert::git_add(fil, repo = repo_sokvag)
  invisible(NULL)
}

# Textbaserad fallback när gadget-paketen saknas eller sessionen inte är
# interaktiv (då krävs strategi = "behall_lokalt"/"behall_inkommande" i anropet).
intern_konflikt_fraga_konsol <- function(repo_sokvag, fil) {
  if (!interactive()) {
    cli::cli_abort(c(
      "Konflikt i {.file {fil}} och sessionen är inte interaktiv.",
      "i" = "Lös manuellt, eller ange {.arg strategi} = \"behall_lokalt\"/\"behall_inkommande\"."
    ))
  }
  cli::cli_h3("Konflikt: {.file {fil}}")
  cat(readLines(file.path(repo_sokvag, fil), warn = FALSE), sep = "\n")
  svar <- tolower(trimws(readline(paste0(
    "Behåll (l)okalt / (i)nkommande / (a)vbryt allt för '", fil, "': "
  ))))
  switch(svar, l = "behall_lokalt", i = "behall_inkommande", "avbryt")
}

# Gadget-fönster: sida-vid-sida-diff för EN konfliktfil. "Lokalt"/"inkommande"
# läses ur index-stegen (:2 / :3) - funkar oavsett om konflikten kom från en
# merge, en pull eller en revert, till skillnad från t.ex. HEAD/MERGE_HEAD som
# bara gäller merge/pull.
intern_konflikt_gadget <- function(repo_sokvag, fil) {
  lokalt <- intern_git_temp_textfil(
    intern_git_blob(repo_sokvag, ":2", fil), "(fil finns inte i den lokala versionen)"
  )
  inkommande <- intern_git_temp_textfil(
    intern_git_blob(repo_sokvag, ":3", fil), "(fil finns inte i inkommande version)"
  )

  ui <- miniUI::miniPage(
    miniUI::gadgetTitleBar(paste("Konflikt:", fil), right = NULL),
    miniUI::miniContentPanel(
      diffr::diffrOutput("diff"),
      shiny::hr(),
      shiny::fluidRow(
        shiny::column(4, shiny::actionButton("lokalt", "Behåll lokalt", class = "btn-primary", width = "100%")),
        shiny::column(4, shiny::actionButton("inkommande", "Behåll inkommande", width = "100%")),
        shiny::column(4, shiny::actionButton("avbryt", "Avbryt allt", class = "btn-danger", width = "100%"))
      )
    )
  )

  server <- function(input, output, session) {
    output$diff <- diffr::renderDiffr(
      diffr::diffr(lokalt, inkommande, before = "Lokalt", after = "Inkommande")
    )
    shiny::observeEvent(input$lokalt,     shiny::stopApp("behall_lokalt"))
    shiny::observeEvent(input$inkommande, shiny::stopApp("behall_inkommande"))
    shiny::observeEvent(input$avbryt,     shiny::stopApp("avbryt"))
  }

  # paneViewer() (inbäddad i RStudios Viewer-flik) i stället för
  # dialogViewer() (ett separat fönster) - dialogViewer() har visat sig
  # ibland inte registrera knappklick korrekt i RStudio Desktop på Windows.
  shiny::runGadget(ui, server, viewer = shiny::paneViewer(minHeight = "maximize"))
}
