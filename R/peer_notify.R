# The marker belongs to a publication, so it survives a lost POST response
# even if the student changes the title, checks off tasks or closes the issue.
peer_notify = function(repo, branch, step, assignee, files, marker) {
  ghclass::arg_is_chr_scalar(repo, step, marker)
  ghclass::arg_is_chr(assignee)
  ghclass::arg_is_chr_scalar(branch, allow_null = TRUE)
  if (!step %in% c("assign", "return") || !nrow(files) ||
      !grepl("^[A-Za-z0-9_.:-]+$", marker) || grepl("--", marker, fixed = TRUE)) {
    cli::cli_abort("Invalid publication step, files or notification marker.")
  }
  tag = paste0("<!-- ghclasspeer:", step, ":", marker, " -->")
  ref = if (is.null(branch)) "HEAD" else branch
  root = paste0("https://github.com/", repo, "/")
  links = list(blob = paste0(root, "blob/", ref, "/"),
               tree = paste0(root, "tree/", ref, "/"),
               commit = paste0(root, "commit/"))
  if (step == "assign") {
    title = "Assigning review"
    label = ":pencil: Complete review"
    body = peer_issue_body_review(files, links)
  } else {
    title = "Returning review"
    label = ":mag: Inspect review"
    body = peer_issue_body_rating(files, links)
  }
  peer_notify_once(repo, tag, title, body, label, assignee)
}

peer_notify_once = function(repo, tag, title, body, label, assignee, check_body = FALSE) {
  request = function(endpoint, ...) {
    tryCatch(
      ghclass::ghclass_api_v3_req(
        endpoint = endpoint, owner = ghclass::get_repo_owner(repo),
        repo = ghclass::get_repo_name(repo), max_wait = 0, ...
      ),
      error = function(e) {
        if (inherits(e, "ghclass_rate_limit_error")) stop(e)
        headers = e[["response_headers"]]
        names_lower = tolower(names(headers))
        limited = inherits(e, "http_error_429") ||
          any(headers[names_lower == "x-ratelimit-remaining"] == "0", na.rm = TRUE) ||
          "retry-after" %in% names_lower ||
          grepl("rate limit|abuse detection|submitted too quickly", conditionMessage(e),
                ignore.case = TRUE)
        if (limited) {
          cli::cli_abort("GitHub rate limit reached. Pause publication and retry later.",
                         class = "ghclass_rate_limit_error", parent = e)
        }
        cli::cli_abort("Could not confirm notification in {.val {repo}}. Check the issues before retrying.",
                       class = "ghclasspeer_notify_error", parent = e)
      }
    )
  }
  number = function(issue) {
    id = if (is.list(issue)) issue[["number"]]
    if (!is.numeric(id) || length(id) != 1L || !is.finite(id) || id < 1 || id != floor(id)) {
      cli::cli_abort("Could not verify an issue number in {.val {repo}}. Inspect the issues before retrying.",
                     class = "ghclasspeer_notify_error")
    }
    id
  }

  issues = request("GET /repos/:owner/:repo/issues", state = "all", limit = Inf)
  valid = function(issue) {
    is.list(issue) && "body" %in% names(issue) &&
      (is.null(issue$body) || (is.character(issue$body) && length(issue$body) == 1L &&
                               !is.na(issue$body)))
  }
  if (!is.list(issues) || !is.null(names(issues)) || !all(vapply(issues, valid, logical(1)))) {
    cli::cli_abort("Could not verify existing issues in {.val {repo}}.",
                   class = "ghclasspeer_notify_error")
  }
  found = purrr::keep(issues, function(issue) {
    is.null(issue$pull_request) && isTRUE(grepl(tag, issue$body, fixed = TRUE))
  })
  if (length(found) > 1L) {
    cli::cli_abort("Multiple issues match this publication in {.val {repo}}.",
                   class = "ghclasspeer_notify_error")
  }
  if (length(found)) {
    if (check_body && !identical(found[[1]]$body, paste(body, tag, sep = "\n\n"))) {
      cli::cli_abort("The existing issue in {.val {repo}} differs from the proposed summary. Inspect it before retrying.")
    }
    return(number(found[[1]]))
  }

  created = request("POST /repos/:owner/:repo/issues", title = title,
                    body = paste(body, tag, sep = "\n\n"),
                    labels = I(label), assignees = I(assignee))
  number(created)
}
