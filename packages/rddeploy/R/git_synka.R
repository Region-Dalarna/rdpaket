# Synka ett lokalt repo som hamnat i otakt med GitHub.
#
# "Synka" och "konflikt" löser två olika problem, men kan mynna ut i samma
# sak. En synk-situation är bara att de två historikerna skiljer sig åt
# (du har egna opushade commits OCH GitHub har nya du saknar) - det är INTE i
# sig en konflikt, bara två historiker som behöver vävas ihop (rebase eller
# merge). En konflikt uppstår bara om SAMMA RADER i samma fil har ändrats på
# olika sätt på båda sidor, så att git inte kan väva ihop dem automatiskt.
# Om rebasen/mergen nedan (intern_synk_rebase()/intern_synk_merge()) råkar ge
# en sådan textkonflikt stannar den och hänvisar till github_los_konflikt() -
# exakt samma mekanism som används vid en konflikt efter github_backa_commit()
# eller en vanlig pull. En synk behöver alltså inte alls ge en konflikt (t.ex.
# om ni ändrat olika filer går det ihop automatiskt).

# Kör git via CLI:n (rebase/merge/log hanteras bättre där än i gert). Returnerar
# en lista med utdata och statuskod; kastar aldrig fel.
intern_git_cli <- function(repo_sokvag, args) {
  ut <- suppressWarnings(
    system2("git", c("-C", shQuote(repo_sokvag), args), stdout = TRUE, stderr = TRUE)
  )
  list(ut = as.character(ut), status = attr(ut, "status") %||% 0L)
}

# Hämta origin och ange hur många commits lokal gren ligger före/efter
# origin/<branch>. NULL om det inte finns någon motsvarande gren på origin.
intern_synk_lage <- function(repo_sokvag, branch) {
  rddeploy_pat()
  gert::git_fetch(remote = "origin", repo = repo_sokvag, verbose = FALSE)
  if (!intern_har_upstream(repo_sokvag)) return(NULL)
  ab <- gert::git_ahead_behind(upstream = paste0("origin/", branch), repo = repo_sokvag)
  list(ahead = ab$ahead, behind = ab$behind)
}

# Inkommande commits (finns på origin men inte lokalt) som textrader.
intern_synk_inkommande <- function(repo_sokvag, branch) {
  res <- intern_git_cli(repo_sokvag, c(
    "log", "--date=short", "--format=%h%x09%ad%x09%an%x09%s",
    paste0("HEAD..origin/", branch)
  ))
  if (!identical(res$status, 0L)) return(character(0))
  res$ut
}

# Lokala commits som inte finns på origin än.
intern_synk_lokala <- function(repo_sokvag, branch) {
  res <- intern_git_cli(repo_sokvag, c(
    "log", "--date=short", "--format=%h%x09%ad%x09%an%x09%s",
    paste0("origin/", branch, "..HEAD")
  ))
  if (!identical(res$status, 0L)) return(character(0))
  res$ut
}

intern_synk_skriv_commits <- function(rader, rubrik) {
  if (length(rader) == 0) return(invisible(NULL))
  cli::cli_h3(rubrik)
  for (r in rader) {
    d <- strsplit(r, "\t", fixed = TRUE)[[1]]
    cli::cli_text("{.code {d[1]}} {d[2]} {d[3]}: {d[4]}")
  }
  invisible(NULL)
}

#' Synka ett lokalt repo med GitHub när de hamnat i otakt
#'
#' Löser det vanliga läget där en push avvisas med `[rejected] ... (fetch
#' first)`: GitHub har commits som saknas lokalt (t.ex. en kollega har pushat),
#' och git vägrar då skriva över dem. Funktionen hämtar ändringarna, visar vad
#' som skiljer och för ihop de två historikerna, och pushar sedan om du vill.
#' Den använder aldrig `--force` och skriver aldrig över något på GitHub.
#'
#' Vad som görs beror på läget:
#' - Lokalt och på GitHub lika: inget att göra.
#' - Bara efter GitHub (inget eget att pusha): snabbspolning.
#' - Bara före GitHub: pushar (om `push = TRUE`).
#' - Både före och efter (divergerat): dina commits läggs ovanpå de
#'   inkommande (`strategi = "rebase"`) eller en sammanslagningscommit skapas
#'   (`"merge"`).
#'
#' Innan något ändras sätts en lokal backup-tagg (`backup-fore-synk-<tid>`) på
#' nuvarande läge, och osparade ändringar i arbetskopian gör att funktionen
#' stannar (committa eller stasha först). Ger en `rebase` en konflikt avbryts
#' den och `merge` provas i stället, så att konflikten kan lösas med
#' [github_los_konflikt()]; kör sedan [github_commit_push()] (eller
#' `github_synka()` igen) för att pusha.
#'
#' **Divergens är inte samma sak som en konflikt.** Att historikerna skiljer
#' sig åt (du har egna opushade commits OCH GitHub har nya du saknar) betyder
#' bara att de behöver vävas ihop - det går oftast automatiskt. En konflikt
#' uppstår bara om SAMMA RADER i samma fil har ändrats på olika sätt på båda
#' sidor, så att git inte kan väva ihop dem själv - och då är det exakt
#' samma sorts konflikt (och samma [github_los_konflikt()]) som efter en
#' vanlig `git pull` eller en krockande [github_backa_commit()].
#'
#' @param repo Reponamn.
#' @param strategi `"rebase"` (standard; rakare historik) eller `"merge"`
#'   (skriver aldrig om dina commits). Bara relevant vid divergerad historik.
#' @param push Pusha efteråt om det finns något att pusha.
#' @param bara_visa Visa bara läget och vad som skulle göras, utan att ändra
#'   något (utöver att hämta från GitHub).
#' @param grundsokvag Föräldermapp. Standard: [rddeploy-config] `gh_mapp`.
#'
#' @return Osynligt `TRUE` om lokalt repo och GitHub är i synk när funktionen
#'   är klar, annars `FALSE` (stoppad, konflikt eller `bara_visa = TRUE`).
#' @seealso [github_commit_push()], [github_los_konflikt()],
#'   [github_backa_commit()]
#' @examples
#' \dontrun{
#' github_synka("hamta_data", bara_visa = TRUE)   # se läget först
#' github_synka("hamta_data")                     # synka och pusha
#' github_synka_analytikernatverket("hamta_data") # Analytikernätverkets repon
#' }
#' @export
github_synka <- function(repo,
                         strategi = c("rebase", "merge"),
                         push = TRUE,
                         bara_visa = FALSE,
                         grundsokvag = intern_gh_mapp()) {
  strategi <- match.arg(strategi)
  repo_sokvag <- file.path(grundsokvag, repo)
  if (!dir.exists(file.path(repo_sokvag, ".git"))) {
    cli::cli_abort("Hittar inget git-repo i {.path {repo_sokvag}}")
  }

  branch <- intern_gh_branch(repo_sokvag)
  lage <- intern_synk_lage(repo_sokvag, branch)
  if (is.null(lage)) {
    cli::cli_alert_warning(
      "{.val {repo}}: grenen {.val {branch}} finns inte på GitHub än - inget att synka mot."
    )
    return(invisible(FALSE))
  }

  cli::cli_alert_info(
    "{.val {repo}} ({branch}): {lage$ahead} commit(s) före och {lage$behind} efter GitHub."
  )
  intern_synk_skriv_commits(intern_synk_inkommande(repo_sokvag, branch), "Nya på GitHub (saknas lokalt)")
  intern_synk_skriv_commits(intern_synk_lokala(repo_sokvag, branch), "Lokala, ännu inte pushade")

  if (lage$ahead == 0 && lage$behind == 0) {
    cli::cli_alert_success("Redan i synk - inget att göra.")
    return(invisible(TRUE))
  }

  atgard <- if (lage$behind == 0) {
    "pusha dina commits"
  } else if (lage$ahead == 0) {
    "snabbspola in ändringarna från GitHub"
  } else if (strategi == "rebase") {
    "lägga dina commits ovanpå de inkommande (rebase)"
  } else {
    "slå ihop historikerna med en merge-commit"
  }
  if (isTRUE(bara_visa)) {
    cli::cli_alert_info("Skulle: {atgard}. Inget ändrat (bara_visa = TRUE).")
    return(invisible(FALSE))
  }

  if (nrow(gert::git_status(repo = repo_sokvag)) > 0) {
    cli::cli_alert_warning(c(
      "{.val {repo}} har osparade ändringar. Committa dem (t.ex. med ",
      "{.fn github_commit_push}) eller stasha dem först - ingenting har ändrats."
    ))
    return(invisible(FALSE))
  }

  if (lage$behind > 0) {
    tagg <- format(Sys.time(), "backup-fore-synk-%Y%m%d-%H%M%S")
    befintliga <- gert::git_tag_list(repo = repo_sokvag)$name
    if (tagg %in% befintliga) {   # två synkar inom samma sekund
      tagg <- paste0(tagg, "-", sum(startsWith(befintliga, tagg)) + 1)
    }
    gert::git_tag_create(tagg, message = "Backup innan github_synka()", repo = repo_sokvag)
    cli::cli_alert_info(
      "Backup-tagg {.val {tagg}} satt. Gå tillbaka med {.code gert::git_reset_hard(\"{tagg}\", repo = \"...\")} vid behov."
    )

    ok <- if (lage$ahead == 0) {
      intern_synk_ff(repo_sokvag, branch)
    } else if (strategi == "rebase") {
      intern_synk_rebase(repo_sokvag, branch)
    } else {
      intern_synk_merge(repo_sokvag, branch)
    }
    if (!isTRUE(ok)) return(invisible(FALSE))
  }

  if (!isTRUE(push)) {
    cli::cli_alert_success("Synkad lokalt. Pusha med {.fn github_commit_push} när du vill.")
    return(invisible(FALSE))
  }

  intern_gh_push(repo_sokvag, branch = branch)
  cli::cli_alert_success("{.val {repo}} är i synk med GitHub.")
  invisible(TRUE)
}

intern_synk_ff <- function(repo_sokvag, branch) {
  res <- intern_git_cli(repo_sokvag, c("merge", "--ff-only", paste0("origin/", branch)))
  if (!identical(res$status, 0L)) {
    cli::cli_alert_danger("Snabbspolningen misslyckades: {paste(res$ut, collapse = ' ')}")
    return(FALSE)
  }
  cli::cli_alert_success("Hämtade in ändringarna från GitHub.")
  TRUE
}

intern_synk_rebase <- function(repo_sokvag, branch) {
  res <- intern_git_cli(repo_sokvag, c("rebase", paste0("origin/", branch)))
  if (identical(res$status, 0L)) {
    cli::cli_alert_success("Dina commits ligger nu ovanpå de inkommande.")
    return(TRUE)
  }
  git_dir <- file.path(repo_sokvag, ".git")
  pagar <- dir.exists(file.path(git_dir, "rebase-merge")) || dir.exists(file.path(git_dir, "rebase-apply"))
  if (pagar) intern_git_cli(repo_sokvag, c("rebase", "--abort"))
  if (!pagar) {
    cli::cli_alert_danger("Rebase misslyckades: {paste(res$ut, collapse = ' ')}")
    return(FALSE)
  }
  cli::cli_alert_warning(c(
    "Rebase gav konflikt och avbröts - samma rader har ändrats på båda sidor, ",
    "så git kunde inte väva ihop historikerna automatiskt. Provar merge i ",
    "stället, så att konflikten kan lösas."
  ))
  intern_synk_merge(repo_sokvag, branch)
}

intern_synk_merge <- function(repo_sokvag, branch) {
  res <- intern_git_cli(repo_sokvag, c("merge", "--no-edit", paste0("origin/", branch)))
  if (identical(res$status, 0L)) {
    cli::cli_alert_success("Historikerna sammanslagna.")
    return(TRUE)
  }
  if (nrow(gert::git_conflicts(repo = repo_sokvag)) > 0) {
    cli::cli_alert_warning(c(
      "Konflikt vid sammanslagningen - samma rader i samma fil(er) har ",
      "ändrats på båda sidor, så git kunde inte väva ihop detta automatiskt. ",
      "Lös den med {.fn github_los_konflikt}, och pusha sedan med ",
      "{.fn github_commit_push}."
    ))
  } else {
    cli::cli_alert_danger("Merge misslyckades: {paste(res$ut, collapse = ' ')}")
  }
  FALSE
}

#' @rdname github_synka
#' @export
github_synka_analytikernatverket <- function(repo,
                                             strategi = c("rebase", "merge"),
                                             push = TRUE,
                                             bara_visa = FALSE,
                                             grundsokvag = intern_gh_mapp_an()) {
  github_synka(repo = repo, strategi = match.arg(strategi), push = push,
               bara_visa = bara_visa, grundsokvag = grundsokvag)
}
