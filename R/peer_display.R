peer_companion = function(form_review, path, prefer_markdown, strip_score) {
  if (!prefer_markdown && !strip_score) return(NULL)
  if (is.null(form_review) || tolower(fs::path_ext(form_review)) != "rmd") {
    cli::cli_abort("Supply an R Markdown review form for the return step.")
  }
  companion = sub("[.][Rr][Mm][Dd]$", ".md", form_review)
  if (tolower(companion) %in% tolower(path)) {
    cli::cli_abort("The review companion cannot also be an assignment file.")
  }
  # A rendered copy can contain the scores even after the Rmd is redacted.
  if (!strip_score) companion
}

peer_remote_display = function(repo, files, folder, branch, form, companion) {
  if (is.null(companion)) return(form)
  paths = paste0(folder, "/", c(form, companion))
  if (!all(paths %in% files[["path"]])) return(form)
  latest = function(path) {
    commits = ghclass::ghclass_api_v3_req(
      endpoint = "GET /repos/:owner/:repo/commits",
      owner = ghclass::get_repo_owner(repo), repo = ghclass::get_repo_name(repo),
      sha = branch, path = path, limit = 1
    )
    if (!length(commits)) return(NA_real_)
    date = commits[[1]][["commit"]][["committer"]][["date"]]
    if (!is.character(date) || length(date) != 1L) return(NA_real_)
    as.numeric(as.POSIXct(date, format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"))
  }
  dates = vapply(paths, latest, numeric(1))
  if (isTRUE(dates[2] >= dates[1])) companion else form
}
