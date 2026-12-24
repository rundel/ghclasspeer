format_rev = function(prefix, suffix) {
  tag = "review"
  if (prefix != "" & suffix == "") {
    list(prefix_review = paste0(prefix, tag, "-"),
         suffix_review = suffix)
  } else {
    list(prefix_review = prefix,
         suffix_review = paste0(suffix, "-", tag))
  }
}


# Helper function for Latin square
latin_square = function(j, n) {
  i = seq_len(n)
  (((i - 1) + (j - 1)) %% n) + 1
}

peer_file_place = function(repo_files, target_repo, folder, file, message, branch, verbose, overwrite) {
  grid = tidyr::expand_grid(folder = folder, file = file)
  purrr::pwalk(
    grid,
    function(folder, file) {
      gh_path = glue::glue("{folder}/{fs::path_file(file)}")

      if (!(gh_path %in% repo_files[['path']]) |
          overwrite) {
        if ((gh_path %in% repo_files[['path']]) & overwrite) {
          sha = repo_files[['sha']][repo_files[['path']] == gh_path]
        } else {
          sha = NULL
        }

        result = peer_repo_put_file(
          repo = target_repo,
          path = gh_path,
          content = ghclass::read_bin_file(file),
          message = message,
          branch = branch,
          verbose = verbose,
          sha = sha
        )
        if (!ghclass::succeeded(result)) {
          cli::cli_abort("Failed to upload {.file {gh_path}} to {.val {target_repo}}.", parent = result$error)
        }
      } else {
        cli::cli_alert_danger( paste(
          'Failed to add {.val {gh_path}} to {.val {target_repo}}: already exists.',
          'If you want to force add this file, re-run the command with {.code overwrite = TRUE}.'
        ) )
      }
    }
  )
}


peer_local_form = function(path) {
  if (is.null(path)) return(list())
  if (!fs::is_file(path) || tolower(fs::path_ext(path)) != "rmd") {
    cli::cli_abort("Expected an existing R Markdown form at {.file {path}}.")
  }
  stats::setNames(list(ghclass::read_bin_file(path)), basename(path))
}

peer_files = function(repos, branch) {
  repos = unique(repos)
  stats::setNames(purrr::map(repos, function(repo) {
    ghclass::repo_files(repo, branch = branch)
  }), repos)
}

repo_files_select = function(files, exclude_pattern) {
  paths = files[["path"]][files[["type"]] == "blob"]
  paths = paths[!grepl("/", paths)]
  if (!length(exclude_pattern)) return(paths)
  paths[!grepl(paste(utils::glob2rx(exclude_pattern), collapse = "|"), paths)]
}

# The text reader drops trailing NUL bytes even when no decoding error occurs.
peer_download_bytes = function(repo, path, branch) {
  file = ghclass::github_api_repo_get_file(repo, path, branch = branch)
  payload = file[["content"]]
  if (!is.character(payload) || length(payload) != 1L || is.na(payload)) {
    cli::cli_abort("Failed to download {.file {path}} from {.val {repo}}.")
  }
  base64enc::base64decode(payload)
}

peer_download = function(repo, files, paths, branch, folder = NULL, strict = FALSE) {
  out = list()
  for (name in paths) {
    path = if (is.null(folder)) name else paste0(folder, "/", name)
    if (!path %in% files[["path"]]) {
      if (strict) cli::cli_abort("Cannot resume. Missing {.file {path}} in {.val {repo}}.")
      cli::cli_warn("Missing {.file {path}} in {.val {repo}}.")
      next
    }
    out[[name]] = peer_download_bytes(repo, path, branch)
  }
  out
}

peer_bytes = function(value) {
  if (is.character(value)) charToRaw(value) else value
}

peer_upload = function(repo, files, folder, content, category, message, branch,
                       overwrite, originals = list(), resume = FALSE) {
  purrr::map_dfr(names(content), function(name) {
    path = paste0(folder, "/", name)
    index = match(path, files[["path"]])
    if (!is.na(index) && !overwrite && !resume) {
      cli::cli_warn("Skipping existing {.file {path}} in {.val {repo}}.")
      return(NULL)
    }
    sha = if (!is.na(index)) files[["sha"]][index]
    original = originals[[name]]
    value = content[[name]]
    changed = !is.null(original) && !identical(peer_bytes(original), peer_bytes(value))
    existing = resume && !is.na(index)
    if (existing) {
      current = peer_download_bytes(repo, path, branch)
      if (identical(peer_bytes(current), peer_bytes(value))) {
        return(tibble::tibble(repo = repo, path = path, target_folder = folder,
                              category = category, commit_sha = NA_character_, previous_edit = changed))
      }
      if (!changed || !identical(peer_bytes(current), peer_bytes(original)) ||
          length(sha) != 1L || is.na(sha) || !nzchar(sha)) {
        cli::cli_abort("Cannot resume. Conflicting file {.file {path}} in {.val {repo}}.")
      }
    }
    put = function(value, sha) {
      res = peer_repo_put_file(repo, path, value, message, branch, sha)
      if (!ghclass::succeeded(res)) {
        cli::cli_abort(c(
          "Failed to upload {.file {path}} to {.val {repo}}.",
          "i" = "Resolve the error and retry with {.code resume = TRUE} to verify existing files."
        ), parent = res$error)
      }
      res$result
    }

    # Commit the baseline first so the issue can link to just the reviewer's edits.
    commit_sha = NA_character_
    if (!is.null(original) && !existing) {
      sha = put(original, sha)$content$sha
    }
    if (is.null(original) || changed) {
      commit_sha = put(value, sha)$commit$sha
    }
    tibble::tibble(repo = repo, path = path, target_folder = folder,
                   category = category, commit_sha = commit_sha, previous_edit = FALSE)
  })
}
