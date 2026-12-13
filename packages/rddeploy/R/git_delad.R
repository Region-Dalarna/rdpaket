# Delade git-hjälpare för konflikthantering (github_los_konflikt()) och
# backning av commits (github_backa_commit()).

# Läs en fils innehåll vid en viss ref (en SHA, "HEAD", ":2" (ours-stage under
# en konflikt), ":3" (theirs-stage), "<sha>~1" m.m.) utan att röra
# arbetskopian. NULL om filen inte finns vid den ref:en (t.ex. en ny fil som
# inte fanns innan, eller en fil som tagits bort).
intern_git_blob <- function(repo_sokvag, ref, path) {
  rader <- suppressWarnings(system2(
    "git", c("-C", shQuote(repo_sokvag), "show", shQuote(paste0(ref, ":", path))),
    stdout = TRUE, stderr = NULL
  ))
  if (!is.null(attr(rader, "status")) && attr(rader, "status") != 0) return(NULL)
  rader
}

# Skriv (eventuellt NULL-) textrader till en temp-fil, för diffr::diffr().
intern_git_temp_textfil <- function(rader, fallback) {
  fil <- tempfile()
  writeLines(if (is.null(rader)) fallback else rader, fil)
  fil
}

# Vilka filer ändrade en commit (jämfört med sin förälder) - oavsett om
# commiten är HEAD eller inte. gert::git_diff() diffar alltid mot HEAD, så
# den räcker inte här; CLI-git med explicit <sha>~1 <sha> gör det.
intern_git_commit_filer <- function(repo_sokvag, sha) {
  rader <- suppressWarnings(system2(
    "git", c("-C", shQuote(repo_sokvag), "diff", "--name-status", paste0(sha, "~1"), sha),
    stdout = TRUE, stderr = NULL
  ))
  if (!is.null(attr(rader, "status")) && attr(rader, "status") != 0) {
    # Ingen förälder - sha är troligen den första commiten i repot.
    rader <- system2(
      "git", c("-C", shQuote(repo_sokvag), "show", "--name-status", "--format=", sha),
      stdout = TRUE
    )
  }
  rader <- rader[nzchar(rader)]
  if (length(rader) == 0) {
    return(data.frame(status = character(), old = character(), new = character(),
                      stringsAsFactors = FALSE))
  }
  bitar <- strsplit(rader, "\t")
  data.frame(
    status = vapply(bitar, `[[`, character(1), 1),
    old    = vapply(bitar, `[[`, character(1), 2),
    new    = vapply(bitar, function(x) x[[length(x)]], character(1)),
    stringsAsFactors = FALSE
  )
}

# shiny + miniUI + diffr + DT krävs för gadget-fönstren. Allt annat i
# funktionerna funkar utan dem (fallback: textfrågor i konsolen).
intern_gadget_tillganglig <- function() {
  requireNamespace("shiny", quietly = TRUE) &&
    requireNamespace("miniUI", quietly = TRUE) &&
    requireNamespace("diffr", quietly = TRUE) &&
    requireNamespace("DT", quietly = TRUE)
}

# Avbryt en pågående, konfliktad git-operation (merge/pull, revert eller
# cherry-pick). gert::git_merge_abort() funkar bara för merge ("There is no
# merge to abort" vid t.ex. en revert-konflikt), så rätt kommando avgörs av
# vilken *_HEAD-fil som faktiskt ligger i .git/.
intern_konflikt_avbryt <- function(repo_sokvag) {
  git_dir <- file.path(repo_sokvag, ".git")
  kommando <- if (file.exists(file.path(git_dir, "REVERT_HEAD"))) {
    c("revert", "--abort")
  } else if (file.exists(file.path(git_dir, "CHERRY_PICK_HEAD"))) {
    c("cherry-pick", "--abort")
  } else {
    c("merge", "--abort")
  }
  system2("git", c("-C", shQuote(repo_sokvag), kommando))
  invisible(NULL)
}

# Slutför en löst konflikt (merge, pull eller revert) via git-CLI:n - INTE
# gert::git_commit(), eftersom bara CLI-git städar undan MERGE_HEAD/
# REVERT_HEAD korrekt efteråt (gert lämnar kvar en död REVERT_HEAD-fil).
intern_konflikt_commit <- function(repo_sokvag, commit_txt = NULL) {
  # Bara relevant för revert/cherry-pick: "lokalt" (ours) där är per definition
  # samma innehåll som redan finns i HEAD, så väljs det för alla filer blir
  # det netto ingen ändring - git vägrar då en tom commit. Gäller INTE merge/
  # pull: där ska en commit skapas även om trädet skulle råka bli oförändrat,
  # eftersom den commiten registrerar själva sammanslagningen (två föräldrar).
  git_dir <- file.path(repo_sokvag, ".git")
  ar_revert_eller_cherry <- file.exists(file.path(git_dir, "REVERT_HEAD")) ||
    file.exists(file.path(git_dir, "CHERRY_PICK_HEAD"))

  if (ar_revert_eller_cherry && nrow(gert::git_status(repo = repo_sokvag)) == 0) {
    intern_konflikt_avbryt(repo_sokvag)
    cli::cli_alert_info(c(
      "Konflikten löstes till exakt samma innehåll som redan fanns - inget ",
      "att committa. Operationen avbröts istället."
    ))
    return(invisible(FALSE))
  }
  status <- if (is.null(commit_txt) || is.na(commit_txt)) {
    system2("git", c("-C", shQuote(repo_sokvag), "commit", "--no-edit"))
  } else {
    system2("git", c("-C", shQuote(repo_sokvag), "commit", "-m", shQuote(commit_txt)))
  }
  if (!identical(status, 0L)) {
    cli::cli_abort("Kunde inte slutföra commiten efter konfliktlösningen.")
  }
  invisible(TRUE)
}
