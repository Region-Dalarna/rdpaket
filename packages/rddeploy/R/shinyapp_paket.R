# Uppdatera ETT namngivet paket (t.ex. rdshinyappar efter en ny säsongsfigur) i flera
# appars renv.lock på en gång - en genväg för det som annars vore en manuell
# renv::update()+snapshot()+commit+push-runda per app. Uppdaterar MEDVETET bara det
# namngivna paketet (renv::update(packages = ...)), aldrig alla paket i lockfilen -
# en okontrollerad uppgradering av t.ex. ggplot2 eller shiny över 12 appar samtidigt
# skulle kräva en genomgång av varenda app för att vara säker på att inget gått sönder.
# Pushar bara till appens default-branch (master/main) - ALDRIG till
# publicera-intern/publicera-publik. Att faktiskt gå live gör du själv, t.ex. med
# shinyapp_publicera(), när du är redo.

#' Uppdatera ett enskilt paket i flera appars renv.lock
#'
#' Kör `renv::update(packages = paket)` i en fräsch R-process per app (samma
#' callr-mönster som renv-bootstrappen i [shinyapp_skapa_med_github_repo()]
#' använder), och committar + pushar `renv.lock` till appens default-branch
#' om något faktiskt ändrades.
#'
#' @param paket Paketnamn, t.ex. `"rdshinyappar"`. Obligatoriskt - inget
#'   `NULL`-default, för att aldrig råka trigga en uppdatering av alla paket.
#' @param appar Reponamn, en vektor med flera, eller `"*"` för alla mappar i
#'   `grundsokvag`. Appar som saknar `paket` i sin `renv.lock`, eller som har
#'   ohanterade lokala ändringar, hoppas över (med en varning/info) istället
#'   för att krascha.
#' @param grundsokvag Föräldermapp. Standard: [rddeploy-config] `gh_mapp`.
#' @param pusha Pusha automatiskt till appens default-branch efter en lyckad
#'   uppdatering. Pushar ALDRIG till `publicera-intern`/`publicera-publik`.
#'
#' @return En `data.frame` med `app`, `status`, `fran_version`,
#'   `till_version` - en rad per app.
#' @export
shinyapp_uppdatera_paket <- function(paket, appar = "*",
                                       grundsokvag = intern_gh_mapp(),
                                       pusha = TRUE) {
  stopifnot(is.character(paket), length(paket) == 1, nzchar(paket))
  if (!requireNamespace("renv", quietly = TRUE) || !requireNamespace("callr", quietly = TRUE)) {
    cli::cli_abort("Paketen {.pkg renv} och {.pkg callr} krävs för {.fn shinyapp_uppdatera_paket}.")
  }
  github_pat <- intern_pat_for_rdshinyappar()

  if (identical(appar, "*")) appar <- list.files(grundsokvag)

  resultat <- purrr::map_dfr(appar, function(app) {
    intern_uppdatera_paket_i_app(app, paket, grundsokvag, pusha, github_pat)
  })

  cli::cli_h3("Sammanfattning: {.pkg {paket}}")
  for (i in seq_len(nrow(resultat))) {
    cli::cli_li("{.val {resultat$app[i]}}: {resultat$status[i]}")
  }
  invisible(resultat)
}

# Läser Version-fältet för ett paket ur en renv.lock. NA om paketet inte finns i lockfilen.
intern_renv_lock_version <- function(lock_fil, paket) {
  lock <- jsonlite::fromJSON(lock_fil, simplifyVector = FALSE)
  pkg <- lock$Packages[[paket]]
  if (is.null(pkg)) NA_character_ else pkg$Version
}

# Uppdatera paket i EN app. Returnerar alltid en endradig data.frame (app, status,
# fran_version, till_version) - fel i en app ska aldrig stoppa de andra apparna i loopen.
intern_uppdatera_paket_i_app <- function(app, paket, grundsokvag, pusha, github_pat) {
  rad <- function(status, fran = NA_character_, till = NA_character_) {
    data.frame(app = app, status = status, fran_version = fran, till_version = till,
              stringsAsFactors = FALSE)
  }

  repo_sokvag <- file.path(grundsokvag, app)
  lock_fil <- file.path(repo_sokvag, "renv.lock")

  if (!dir.exists(file.path(repo_sokvag, ".git"))) {
    cli::cli_alert_warning("{.val {app}}: inget git-repo, hoppar över.")
    return(rad("hoppar_over_ej_repo"))
  }
  if (!file.exists(lock_fil)) {
    cli::cli_alert_info("{.val {app}}: ingen renv.lock, hoppar över.")
    return(rad("hoppar_over_ingen_renv"))
  }

  version_fore <- intern_renv_lock_version(lock_fil, paket)
  if (is.na(version_fore)) {
    cli::cli_alert_info("{.val {app}}: använder inte {.pkg {paket}}, hoppar över.")
    return(rad("hoppar_over_saknar_paketet"))
  }

  st <- gert::git_status(repo = repo_sokvag)
  if (nrow(st) > 0) {
    cli::cli_alert_warning("{.val {app}}: ohanterade ändringar - hoppar över.")
    return(rad("hoppar_over_ohanterade_andringar", fran = version_fore))
  }

  # Pulla innan vi committar ovanpå en lokal branch som kan ligga efter origin - annars
  # lyckas commiten men pushen längre ner misslyckas (icke-snabbspolningsbar).
  if (intern_har_upstream(repo_sokvag)) {
    fel_pull <- tryCatch({ gert::git_pull(repo = repo_sokvag); NULL },
                         error = function(e) conditionMessage(e))
    if (!is.null(fel_pull)) {
      cli::cli_alert_danger("{.val {app}}: kunde inte pulla innan uppdatering - hoppar över: {fel_pull}")
      return(rad("fel", fran = version_fore))
    }
  }

  cli::cli_alert_info("{.val {app}}: kollar {.pkg {paket}} (nu {version_fore}) ...")
  fel <- NULL
  tryCatch({
    callr::r(
      func = function(project, packages, github_pat) {
        if (nzchar(github_pat)) Sys.setenv(GITHUB_PAT = github_pat)
        renv::update(packages = packages, project = project, prompt = FALSE)
        renv::snapshot(project = project, prompt = FALSE)
      },
      args = list(project = repo_sokvag, packages = paket, github_pat = github_pat)
    )
  }, error = function(e) fel <<- conditionMessage(e))

  if (!is.null(fel)) {
    cli::cli_alert_danger("{.val {app}}: {fel}")
    return(rad("fel", fran = version_fore))
  }

  # Jämför via faktisk git-status, inte bara versionssträngen - ett renv::snapshot() utan någon
  # egentlig ändring ska aldrig generera en commit.
  st_efter <- gert::git_status(repo = repo_sokvag)
  if (nrow(st_efter) == 0) {
    cli::cli_alert_info("{.val {app}}: {.pkg {paket}} redan på senaste versionen ({version_fore}).")
    return(rad("redan_senaste", fran = version_fore, till = version_fore))
  }

  version_efter <- intern_renv_lock_version(lock_fil, paket)
  # git_add(".") - INTE bara "renv.lock": renv::update()/snapshot() kan också skriva om
  # renv/activate.R (synkar den inbäddade bootstrap-koden mot den renv-version som faktiskt
  # kördes) - lämnas den okommitterad blockerar den nästa steg (t.ex. shinyapp_publicera()s
  # "ohanterade ändringar"-koll). Säkert att lägga till allt här eftersom repot bevisligen var
  # rent innan renv::update() kördes (se st-kollen ovan) - allt som är smutsigt nu kommer
  # därför garanterat från den operationen, inget annat.
  gert::git_add(".", repo = repo_sokvag)
  andra_filer <- setdiff(st_efter$file, "renv.lock")
  meddelande <- paste0(
    "Uppdaterar ", paket, " ", version_fore, " -> ", version_efter, " (renv.lock)",
    if (length(andra_filer) > 0) paste0(" + ", paste(andra_filer, collapse = ", "))
  )
  gert::git_commit(meddelande, repo = repo_sokvag)
  if (isTRUE(pusha)) intern_gh_push(repo_sokvag, branch = intern_gh_branch(repo_sokvag))

  status <- if (isTRUE(pusha)) "uppdaterad_och_pushad" else "uppdaterad_ej_pushad"
  cli::cli_alert_success(
    "{.val {app}}: {.pkg {paket}} {version_fore} -> {version_efter}{if (isTRUE(pusha)) ' (pushat)' else ''}."
  )
  rad(status, fran = version_fore, till = version_efter)
}
