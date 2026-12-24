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

      if (ghclass::succeeded(res)) {
        created = TRUE
        error = NA
      } else {
        created = FALSE
        error = conditionMessage(res[["error"]])
      }
      tibble::tibble(
        repo = repo,
        label = name,
        created = created,
        error = error
      )
    })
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

  # TODO: Improve messaging about label creation
  # Note that the 422 error likely means that the label already exists.
  if (verbose)
    peer_issue_label_apply_msg(out)

  if (show_label_result)
    out

}

peer_issue_label_apply_msg = function(label_df) {
  purrr::walk(
    unique(label_df[["label"]]),
    function(x) {
      repo_label_yes = label_df[["repo"]][label_df[["label"]] == x & label_df[["created"]]]
      repo_label_no = label_df[["repo"]][label_df[["label"]] == x & !label_df[["created"]]]

      n_yes = length(repo_label_yes)
      n_no = length(repo_label_no)

      if (n_yes > 0)
        cli::cli_alert_success(
          "Created label {.val {x}} for {.val {n_yes}} repositories."
        )

      if (n_no > 0)
        cli::cli_alert_danger(
          "Failed to create label {.val {x}} for {.val {n_no}} repositories. The label may already exist. Re-run with `show_label_result = TRUE` for more information."
        )
    }
  )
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
