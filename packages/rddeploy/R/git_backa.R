#' Backa en commit, eller till en specifik commit
#'
#' Ångrar ändringar genom att skapa EN NY commit - aldrig genom att skriva om
#' historiken (`git reset --hard` + force-push), eftersom det kan radera
#' commits som redan finns hos andra, eller i deploy-historiken, helt tyst.
#'
#' Utan `commit` backas bara den senaste commiten. Anges en äldre commit (eller
#' väljs en sådan i gadget-listan) finns två sätt:
#' - `"angra_endast_denna"`: ångrar bara den valda commitens egna ändringar,
#'   rör inget annat (`git revert`). Kan ge en konflikt om nyare commits rör
#'   samma rader - lös den då med [github_los_konflikt()] och pusha sedan
#'   själv.
#' - `"aterstall_allt_hit"`: återställer filerna till exakt det skick de hade
#'   VID den valda commiten (dess egna ändringar ingår och behålls) och kastar
#'   bort ALLA ändringar i commits som kom EFTER den, som en enda ny commit.
#'
#' Finns `shiny`, `miniUI`, `diffr` och `DT` installerade, sessionen är
#' interaktiv och `commit` inte redan är angiven, öppnas ett gadget-fönster
#' med hela commit-historiken att välja ur (du slipper slå upp SHA:n på
#' GitHub), en diff-vy för den valda commiten, och - om det ligger commits
#' emellan - valet mellan de två sätten ovan.
#'
#' @param repo Reponamn.
#' @param commit SHA (kort eller lång), eller `NULL` för senaste commiten.
#'   Lämna tom i en interaktiv session för att välja i gadget-listan istället.
#' @param metod `"angra_endast_denna"` eller `"aterstall_allt_hit"`, se ovan.
#'   Bara relevant om `commit` inte redan är den senaste (och ignoreras då den
#'   är det).
#' @param grundsokvag Föräldermapp. Standard: [rddeploy-config] `gh_mapp`.
#' @param pusha Pusha automatiskt efter en lyckad backning.
#' @param forhandsgranska Visa gadget-fönster (om tillgängligt och `commit`
#'   inte redan är angiven) innan backningen görs.
#' @param max_lista Hur många commits gadget-listan visar, och hur långt
#'   tillbaka ett angivet kort `commit`-SHA får slås upp.
#'
#' @return Osynligt `TRUE` om något backades och committades, annars `FALSE`.
#' @export
github_backa_commit <- function(repo,
                                commit = NULL,
                                metod = c("angra_endast_denna", "aterstall_allt_hit"),
                                grundsokvag = intern_gh_mapp(),
                                pusha = TRUE,
                                forhandsgranska = TRUE,
                                max_lista = 30) {
  metod <- match.arg(metod)
  repo_sokvag <- intern_shinyapp_repo_dir(repo, grundsokvag)

  st <- gert::git_status(repo = repo_sokvag)
  if (nrow(st) > 0) {
    cli::cli_abort("Repot har ohanterade ändringar - committa eller stasha först.")
  }

  gadget_mojlig <- forhandsgranska && is.null(commit) && interactive()
  gadget_ok <- gadget_mojlig && intern_gadget_tillganglig()

  if (gadget_mojlig && !gadget_ok) {
    cli::cli_alert_warning(c(
      "Gadget-fönstret kräver paketen {.pkg shiny}, {.pkg miniUI}, {.pkg diffr} ",
      "och {.pkg DT} - minst ett saknas, så backar senaste commiten direkt utan ",
      "att fråga."
    ))
  }

  if (gadget_ok) {
    val <- intern_backa_gadget(repo_sokvag, max_lista = max_lista)
    if (is.null(val)) {
      cli::cli_alert_info("Avbröt - inget backat.")
      return(invisible(FALSE))
    }
    commit <- val$sha
    metod  <- val$metod
  }

  senaste <- gert::git_log(max = 1, repo = repo_sokvag)$commit[1]

  if (is.null(commit)) {
    sha <- senaste
  } else {
    logg <- gert::git_log(max = max_lista, repo = repo_sokvag)
    hit <- logg$commit[startsWith(logg$commit, commit)]
    if (length(hit) != 1) {
      cli::cli_abort(c(
        "Hittar inte en unik commit som matchar {.val {commit}} bland de senaste {max_lista}.",
        "i" = "Höj {.arg max_lista} om den ligger längre tillbaka."
      ))
    }
    sha <- hit
  }

  ar_senaste <- identical(sha, senaste)
  if (ar_senaste) metod <- "angra_endast_denna"

  cli::cli_alert_info("{if (metod == 'angra_endast_denna') 'Ångrar' else 'Återställer allt till'} commit {.val {substr(sha, 1, 7)}} i {.val {repo}} ...")

  if (metod == "angra_endast_denna") {
    status <- system2("git", c("-C", shQuote(repo_sokvag), "revert", "--no-edit", sha))
    atgard_txt <- paste0("Ångrade commit ", substr(sha, 1, 7))
  } else {
    status <- intern_backa_aterstall_allt(repo_sokvag, sha)
    atgard_txt <- paste0("Återställde allt till commit ", substr(sha, 1, 7))
  }

  if (!identical(status, 0L)) {
    cli::cli_alert_warning(c(
      "Backningen gav en konflikt i {.val {repo}}. ",
      "Lös den med {.run rddeploy::github_los_konflikt(\"{repo}\")} och pusha sedan själv."
    ))
    return(invisible(FALSE))
  }

  cli::cli_alert_success("{atgard_txt} i {.val {repo}}.")

  if (pusha) {
    intern_gh_push(repo_sokvag, branch = intern_gh_branch(repo_sokvag))
    cli::cli_alert_success("Pushat.")
  }
  invisible(TRUE)
}

# Återställ hela arbetskopian/index till en äldre commits träd (git read-tree
# --reset -u gör både index och arbetskopia, så t.ex. filer skapade EFTER sha
# tas bort - till skillnad från "git checkout <sha> -- .", som bara rör filer
# som redan finns i den gamla trädet). Committas sedan som en vanlig commit
# ovanpå nuvarande HEAD - ingen historieomskrivning. Returnerar 0L vid lyckat
# resultat, i övrigt system2()s felkod.
intern_backa_aterstall_allt <- function(repo_sokvag, sha) {
  status <- system2("git", c("-C", shQuote(repo_sokvag), "read-tree", "--reset", "-u", sha))
  if (!identical(status, 0L)) return(status)
  st <- gert::git_status(repo = repo_sokvag)
  if (nrow(st) == 0) {
    cli::cli_alert_info("Inget att återställa - arbetskopian är redan som vid denna commit.")
    return(0L)
  }
  gert::git_commit(paste0("Återställer till commit ", substr(sha, 1, 7)), repo = repo_sokvag)
  0L
}

# Gadget-fönster: commit-historik att välja ur (ingen uppslagning på GitHub
# behövs), diff-vy per fil för den valda commiten, och - om det inte är den
# senaste - valet mellan de två backningssätten. Returnerar
# list(sha = ..., metod = ...), eller NULL om avbrutet.
intern_backa_gadget <- function(repo_sokvag, max_lista = 30) {
  logg <- gert::git_log(max = max_lista, repo = repo_sokvag)
  lista <- data.frame(
    sha        = logg$commit,
    sha_kort   = substr(logg$commit, 1, 7),
    datum      = format(logg$time, "%Y-%m-%d %H:%M"),
    forfattare = sub(" <.*", "", logg$author),
    meddelande = sub("\n.*$", "", logg$message),
    stringsAsFactors = FALSE
  )
  senaste_sha <- lista$sha[1]

  # Backa/Avbryt ligger i titelraden (alltid synliga, oavsett hur mycket man
  # scrollar i innehållet nedanför) - samma mönster som RStudios egna
  # gadgets, i stället för knappar längst ner som annars är lätta att missa.
  ui <- miniUI::miniPage(
    miniUI::gadgetTitleBar(
      "Backa en commit",
      left  = miniUI::miniTitleBarCancelButton("avbryt", "Avbryt"),
      right = miniUI::miniTitleBarButton("backa", "Backa", primary = TRUE)
    ),
    miniUI::miniContentPanel(
      DT::DTOutput("historik", height = "450px"),
      shiny::hr(),
      shiny::uiOutput("metod_val"),
      shiny::hr(),
      shiny::uiOutput("diffar")
    )
  )

  server <- function(input, output, session) {
    vald <- shiny::reactiveVal(senaste_sha)

    output$historik <- DT::renderDT({
      DT::datatable(
        lista[, c("sha_kort", "datum", "forfattare", "meddelande")],
        colnames = c("Commit", "Datum", "Författare", "Meddelande"),
        selection = list(mode = "single", selected = 1),
        rownames = FALSE,
        options = list(pageLength = 10)
      )
    })

    shiny::observeEvent(input$historik_rows_selected, {
      i <- input$historik_rows_selected
      if (length(i) == 1) vald(lista$sha[i])
    })

    # Valet av backningssätt visas direkt under commit-listan - INTE under
    # diffarna, som annars kan bli så långa att valet (och knapparna, innan
    # den här ändringen) krävde scroll för att ens upptäckas.
    output$metod_val <- shiny::renderUI({
      sha <- vald()
      ar_senaste <- identical(sha, senaste_sha)
      shiny::tagList(
        shiny::strong(paste0(substr(sha, 1, 7), " - ", lista$meddelande[lista$sha == sha])),
        if (ar_senaste) {
          shiny::div(
            style = "color:#666; margin-top:4px;",
            "Senaste commiten - ångras direkt (git revert)."
          )
        } else {
          shiny::radioButtons(
            "metod", "Hur vill du backa till denna commit?",
            choices = c(
              "Ångra bara denna commit"                                                           = "angra_endast_denna",
              "Återställ allt till OCH MED denna commit (kasserar allt som kom EFTER den, inte den själv)" = "aterstall_allt_hit"
            )
          )
        }
      )
    })

    output$diffar <- shiny::renderUI({
      sha <- vald()
      forre <- paste0(sha, "~1")
      diffar <- intern_git_commit_filer(repo_sokvag, sha)

      for (i in seq_len(nrow(diffar))) {
        local({
          ii <- i
          fore <- intern_git_temp_textfil(
            intern_git_blob(repo_sokvag, forre, diffar$old[ii]), "(fil fanns inte)"
          )
          efter <- intern_git_temp_textfil(
            intern_git_blob(repo_sokvag, sha, diffar$new[ii]), "(fil borttagen)"
          )
          output[[paste0("diff_", ii)]] <- diffr::renderDiffr(
            diffr::diffr(fore, efter, before = "Före", after = "Efter")
          )
        })
      }

      lapply(seq_len(nrow(diffar)), function(i) {
        shiny::tagList(shiny::h5(diffar$new[i]), diffr::diffrOutput(paste0("diff_", i), height = "250px"))
      })
    })

    shiny::observeEvent(input$backa, {
      sha <- vald()
      metod <- if (identical(sha, senaste_sha)) "angra_endast_denna" else input$metod
      shiny::stopApp(list(sha = sha, metod = metod))
    })
    shiny::observeEvent(input$avbryt, shiny::stopApp(NULL))
  }

  # paneViewer() (inbäddad i RStudios Viewer-flik) i stället för
  # dialogViewer() (ett separat fönster) - dialogViewer() har visat sig
  # ibland inte registrera knappklick korrekt i RStudio Desktop på Windows.
  shiny::runGadget(ui, server, viewer = shiny::paneViewer(minHeight = "maximize"))
}
