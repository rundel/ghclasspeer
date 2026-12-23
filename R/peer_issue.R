github_api_label_create = function(repo, name, color, description) {
  ghclass::ghclass_api_v3_req(
    endpoint = "POST /repos/:owner/:repo/labels",
    owner = ghclass::get_repo_owner(repo),
    repo = ghclass::get_repo_name(repo),
    name = name,
    color = color,
    description = description
  )
}

peer_issue_label_create = function(repo) {
  ghclass::arg_is_chr(repo)

  name = c(":pencil: Complete review", ":mag: Inspect review")
  color = c("ff004d", "ffb400")
  desc = c("Please complete review", "Please inspect and rate review")

  purrr::pmap_dfr(
    list(name, color, desc),
    function(name, color, desc) {
      res = purrr::safely(github_api_label_create)(
        repo = repo,
        name = name,
        color = color,
        description = desc
      )

      status = if (ghclass::succeeded(res)) "created" else peer_label_failure(res$error, repo, name)
      tibble::tibble(
        repo = repo, label = name, created = status == "created", status = status,
        error = if (status == "failed") conditionMessage(res$error) else NA_character_
      )
    })
}

peer_label_failure = function(e, repo, name, lookup = TRUE) {
  content = if (is.list(e$response_content)) e$response_content else list()
  details = content$errors
  reason = paste(c(conditionMessage(e), content$message, unlist(details)), collapse = " ")
  if (inherits(e, c("ghclass_rate_limit_error", "http_error_429")) ||
      any(e$response_headers["x-ratelimit-remaining"] == "0", na.rm = TRUE) ||
      grepl("rate limit|abuse detection|submitted too quickly", reason, ignore.case = TRUE)) {
    cli::cli_abort("Label setup was rate limited in {.val {repo}}. Retry later.",
                   class = "ghclass_rate_limit_error", parent = e)
  }
  if (!lookup || !inherits(e, "http_error_422")) return("failed")
  if (length(details)) {
    duplicate = vapply(details, function(x) {
      is.list(x) && identical(x$code, "already_exists") && identical(x$field, "name")
    }, logical(1))
    if (all(duplicate)) return("existing")
    if (any(vapply(details, function(x) is.list(x) && !is.null(x$code), logical(1)))) {
      return("failed")
    }
  }

  # Only an ambiguous 422 warrants a read. Never change an existing label.
  found = tryCatch(
    ghclass::ghclass_api_v3_req(
      endpoint = "GET /repos/:owner/:repo/labels/:name", owner = ghclass::get_repo_owner(repo),
      repo = ghclass::get_repo_name(repo), name = name
    ),
    error = function(err) {
      peer_label_failure(err, repo, name, lookup = FALSE)
      NULL
    }
  )
  if (identical(found$name, name)) "existing" else "failed"
}


peer_issue_label_apply = function(org, repo = NULL, filter = NULL,
                                  exclude = FALSE, verbose = FALSE,
                                  show_label_result = FALSE) {
  ghclass::arg_is_chr_scalar(org)
  ghclass::arg_is_chr_scalar(filter, allow_null = TRUE)
  ghclass::arg_is_chr(repo, allow_null = TRUE)
  ghclass::arg_is_lgl(exclude, verbose, show_label_result)

  if (is.null(repo)) {
    repo = ghclass::org_repos(
      org = org,
      filter = filter,
      exclude = exclude,
      full_repo = TRUE
    )
  }

  cli::cli_alert_info("Applying labels: This might take a moment ...")
  out = purrr::map_dfr(repo, ~ peer_issue_label_create(.x))

  failures = out$repo[out$status == "failed"]
  if (length(failures)) {
    cli::cli_warn(c(
      "Failed to create {length(failures)} label{?s} in {.val {unique(failures)}}.",
      i = "Use {.code show_label_result = TRUE} to see individual errors."
    ))
  }
  if (verbose) {
    cli::cli_alert_info("Created {sum(out$status == 'created')} labels. {sum(out$status == 'existing')} already existed.")
  }
  if (show_label_result) out
}


peer_issue_opening = function(step) {
  if (step == "review") {
    "Your peers' assignments have been added to this review repository."
  } else {
    "The feedback from your peers has been added to your repository."
  }
}

peer_pending_repos = function(repos, title, step, overwrite) {
  if (overwrite) cli::cli_abort("Cannot combine {.arg resume} with {.arg overwrite}.")
  # repo_issues() returns zero rows both for a failed read and an empty list.
  purrr::keep(unique(repos), function(repo) {
    issues = ghclass::ghclass_api_v3_req(
      endpoint = "GET /repos/:owner/:repo/issues", state = "all", limit = Inf,
      owner = ghclass::get_repo_owner(repo), repo = ghclass::get_repo_name(repo)
    )
    if (!is.list(issues) || is.null(issues)) {
      cli::cli_abort("Could not verify existing issues in {.val {repo}}.")
    }
    !any(purrr::map_lgl(issues, function(issue) {
      if (!is.null(issue$pull_request)) return(FALSE)
      if (!identical(issue$title, title)) return(FALSE)
      if (!isTRUE(startsWith(as.character(issue$body), peer_issue_opening(step)))) {
        cli::cli_abort("Inspect the existing {.val {title}} issue in {.val {repo}} before resuming.")
      }
      TRUE
    }))
  })
}

peer_issue_create = function(out, title, step,
                             assignees, branch = NULL) {
  ghclass::arg_is_chr_scalar(step, title)
  ghclass::arg_is_chr_scalar(branch, allow_null = TRUE)

  if (is.null(out[['repo']])) {
    return(invisible(NULL))
  }

  url_branch = if (is.null(branch)) "HEAD" else branch

  repos = unique(out[["repo"]])
  bodies = purrr::map_chr(
    repos,
    function(r) {
      sub = out[out[['repo']] == r, ]

      url_start = list(
        blob = paste0("https://github.com/", r, "/blob/", url_branch, "/"),
        tree = paste0("https://github.com/", r, "/tree/", url_branch, "/"),
        commit = paste0("https://github.com/", r, "/commit/")
      )

      if (step == "review") {
        peer_issue_body_review(sub, url_start)
      } else {
        peer_issue_body_rating(sub, url_start)
      }
    }
  )
  label = if (step == "review") ":pencil: Complete review" else ":mag: Inspect review"
  results = ghclass::issue_create(
    repo = repos, title = title, body = bodies, labels = label,
    assignees = as.list(unname(assignees[repos]))
  )
  failed = purrr::map_lgl(results, function(x) is.list(x) && ghclass::failed(x))
  if (any(failed)) {
    cli::cli_abort(c(
      "Failed to create issues in {.val {repos[failed]}}.",
      "i" = "Fix the issue error and rerun with {.code resume = TRUE} to verify existing files and retry notifications."
    ))
  }
  invisible(repos)
}


peer_issue_body_review = function(sub, url_start) {
  aut = unique(sub[['target_folder']])

  rev_txt = purrr::map_chr(
    aut,
    function(y) {
      paste(
        glue::glue("**For {y}**"),
        issue_txt_assignment(
          sub = sub,
          aut = y,
          url_start = url_start
        ),
        issue_txt_complete_review(
          sub = sub,
          aut = y,
          url_start = url_start
        ),
        sep = "\n"
      )
    }
  )

  paste0(
    peer_issue_opening("review"), "\n\n",
    "To start the review process, please clone the review repository as a new Version Control Project in RStudio to your local machine. Don't forget to commit and push your work when you are done.\n\n",
    'After you cloned the review repository, please complete the following tasks for each of the authors:\n\n',
    paste(rev_txt, collapse = "\n\n"),
    "\n\n",
    "You may use the check boxes to keep track of your progress."
  )
}

issue_txt_assignment = function(sub, aut, url_start) {
  tmp = sub[sub[['category']] == "assignment" &
              sub[['target_folder']] == aut,]

  if (nrow(tmp) > 0) {
    url = glue::glue("{url_start[['tree']]}{aut}")
    glue::glue("- [ ] Review [assignment file(s)]({url}).")
  }
}

issue_txt_complete_review = function(sub, aut, url_start) {
  tmp = sub[sub[['category']] == "review" &
              sub[['target_folder']] == aut,]

  if (nrow(tmp) > 0) {
    ghclass::arg_is_chr_scalar(tmp[['path']])
    url = glue::glue("{url_start[['blob']]}{tmp[['path']]}")
    path_txt = sub(glue::glue("{aut}/"), "", tmp[['path']])
    glue::glue("- [ ] Fill out review form: [{path_txt}]({url}).")
  }
}


peer_issue_body_rating = function(sub, url_start) {
  rev = unique(sub[['target_folder']])

  rev_txt = purrr::map_chr(
    rev,
    function(y) {
      paste(
        glue::glue("**From {y}**"),
        issue_txt_diff(
          sub = sub,
          rev = y,
          url_start = url_start
        ),
        issue_txt_read_review(
          sub = sub,
          rev = y,
          url_start = url_start
        ),
        issue_txt_complete_rating(
          sub = sub,
          rev = y,
          url_start = url_start
        ),
        sep = "\n"
      )
    }
  )

  paste0(
    peer_issue_opening("rating"), "\n\n",
    "To finish the assignment, please pull changes into your assignment repository and complete the tasks below. Don't forget to commit and push your work when you are done.\n\n",
    paste(rev_txt, collapse = "\n\n"),
    "\n\n\n",
    "*You may use the check boxes to keep track of your progress*."
  )
}

issue_txt_diff = function(sub, rev, url_start) {
  tmp = sub[sub[['category']] == "assignment" & sub[['target_folder']] == rev,]

  diff_txt = purrr::map_chr(
    seq_len(nrow(tmp)),
    function(z) {
      path_txt = sub(glue::glue("{rev}/"), "", tmp[['path']][z])
      if (!is.na(tmp[['commit_sha']][z])) {
        commit_url = paste0(url_start[['commit']], tmp[['commit_sha']][z])
        glue::glue("- [ ] Review changes suggested for [{path_txt}]({commit_url}).")
      } else if (isTRUE(tmp[["previous_edit"]][z])) {
        blob_url = paste0(url_start[['blob']], tmp[['path']][z])
        glue::glue("- [ ] Review changes suggested for [{path_txt}]({blob_url}).")
      } else {
        blob_url = paste0(url_start[['blob']], tmp[['path']][z])
        glue::glue("- [ ] No direct edits were made to [{path_txt}]({blob_url}).")
      }
    }
  )
  paste(diff_txt, collapse = "\n")
}

issue_txt_read_review = function(sub, rev, url_start) {
  tmp = sub[sub[['category']] == "review" & sub[['target_folder']] == rev,]

  if (nrow(tmp) > 0) {
    ghclass::arg_is_chr_scalar(tmp[['path']])
    url = glue::glue("{url_start[['blob']]}{tmp[['path']]}")
    path_txt = sub(glue::glue("{rev}/"), "", tmp[['path']])
    glue::glue("- [ ] Read review: [{path_txt}]({url}).")
  }
}


issue_txt_complete_rating = function(sub, rev, url_start) {
  tmp = sub[sub[['category']] == "rating" &
              sub[['target_folder']] == rev,]

  if (nrow(tmp) > 0) {
    ghclass::arg_is_chr_scalar(tmp[['path']])
    url = glue::glue("{url_start[['blob']]}{tmp[['path']]}")
    path_txt = sub(glue::glue("{rev}/"), "", tmp[['path']])
    glue::glue("- [ ] Fill out rating form: [{path_txt}]({url}).")
  }
}
