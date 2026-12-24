peer_scores = function(org, roster, form, prefix, suffix, write_csv, local_root,
                       rating, double_blind, template, rubric, layout = "wide", branch = NULL) {
  ghclass::arg_is_chr_scalar(org, prefix, suffix, form)
  ghclass::arg_is_chr_scalar(local_root, branch, allow_null = TRUE)
  ghclass::arg_is_lgl_scalar(write_csv, double_blind)
  if (tolower(fs::path_ext(form)) != "rmd") {
    ghclass::cli_stop("The feedback form must be an {.file .Rmd} file.")
  }
  if (!is.null(local_root)) {
    if (!is.null(branch)) cli::cli_abort("Omit {.arg branch} for local snapshots.")
    if (!dir.exists(local_root)) ghclass::cli_stop("Cannot locate directory {.file {local_root}}.")
    local_root = fs::path_real(local_root)
  }

  roster = peer_roster_process(roster)
  tags = format_rev(prefix, suffix)
  rdf = peer_roster_format_cols(org, roster, prefix, suffix, tags$prefix_review, tags$suffix_review)
  if (rating) {
    if (layout == "wide" && "team_members" %in% names(roster)) {
      cli::cli_abort("Use {.code layout = 'long'} for individual ratings of team reviews.")
    }
    repos = rdf$repo_aut
    folders = if (double_blind) rdf$rev_no else rdf$rev
    users = rdf$rev
    if (layout == "wide" && anyDuplicated(data.frame(users, rdf$rev_no))) {
      ghclass::cli_stop("A reviewer appears repeatedly in one slot. Use {.code layout = 'long'} to keep each rating.")
    }
  } else {
    repos = rdf$repo_rev_review
    folders = rdf$aut_random
    users = rdf$aut
  }

  fields = peer_score_fields(template, rubric)
  values = NULL
  for (i in seq_along(repos)) {
    path = paste0(folders[i], "/", form)
    contents = peer_read_form(repos[i], path, local_root, branch)
    if (is.null(contents)) {
      cli::cli_warn("Could not read {.file {path}} in {.val {repos[i]}}.")
      next
    }
    scores = tryCatch(peer_parse_scores(contents), error = function(e) {
      cli::cli_abort("Invalid form {.file {path}} in {.val {repos[i]}}.", parent = e)
    })
    if (is.null(fields)) fields = names(scores)
    if (!setequal(names(scores), fields)) {
      cli::cli_abort("Inconsistent score fields in {.file {path}} in {.val {repos[i]}}.")
    }
    if (!is.null(rubric)) {
      for (field in fields[!is.na(scores[fields])]) {
        bounds = if (is.list(rubric)) rubric[[field]] else rubric
        score = suppressWarnings(as.numeric(scores[[field]]))
        if (!is.finite(score) || score < bounds[1] || score > bounds[2]) {
          cli::cli_abort(c(
            "Invalid score for {.field {field}} in {.file {path}} in {.val {repos[i]}}.",
            i = "Expected a number between {bounds[1]} and {bounds[2]}."
          ))
        }
      }
    }
    if (is.null(values)) values = matrix(NA_character_, nrow(rdf), length(fields))
    values[i, ] = scores[fields]
  }

  if (is.null(values)) ghclass::cli_stop("No readable forms found. No scores were saved.")
  labels = paste0(if (rating) "c" else "q", seq_along(fields))
  if (layout == "long") {
    out = tibble::tibble(user = users, author_id = rdf$aut_random, rev_no = rdf$rev_no)
    out[labels] = as.data.frame(values, stringsAsFactors = FALSE)
  } else {
    out = roster
    for (slot in unique(rdf$rev_no)) {
      rows = which(rdf$rev_no == slot)
      order = rows[match(roster$user, users[rows])]
      out[paste0(slot, "_", labels)] = as.data.frame(values[order, , drop = FALSE], stringsAsFactors = FALSE)
    }
  }
  if (write_csv) {
    tag = sub("-$", "", prefix)
    fname = paste0(if (rating) "autscores" else "revscores",
                   if (nzchar(tag)) paste0("-", tag), ".csv")
    readr::write_csv(out, fname)
    cli::cli_alert_success("Saved file {.val {fname}} to working directory.")
    return(invisible(out))
  }
  out
}

peer_score_fields = function(template, rubric) {
  fields = NULL
  if (!is.null(template)) {
    ghclass::arg_is_chr_scalar(template)
    if (!fs::is_file(template)) cli::cli_abort("Missing template {.file {template}}.")
    fields = names(peer_parse_scores(readr::read_file(template)))
  }
  if (is.null(rubric)) return(fields)

  valid_bounds = function(x) {
    is.numeric(x) && is.null(dim(x)) && length(x) == 2 &&
      all(is.finite(x)) && x[1] <= x[2]
  }
  if (is.list(rubric)) {
    keys = names(rubric)
    if (!length(keys) || anyNA(keys) || any(!nzchar(keys)) || anyDuplicated(keys) ||
        !all(vapply(rubric, valid_bounds, logical(1)))) {
      cli::cli_abort("Supply one named pair of finite lower and upper limits per rubric field.")
    }
    if (is.null(fields)) fields = keys
    if (!setequal(keys, fields)) cli::cli_abort("Rubric names must match the template fields.")
  } else if (!valid_bounds(rubric)) {
    cli::cli_abort("Supply finite lower and upper limits or a named list of pairs for {.arg rubric}.")
  }
  fields
}

peer_read_form = function(repo, path, local_root, branch = NULL) {
  if (is.null(local_root)) {
    return(ghclass::repo_get_file(repo, path, branch = branch, quiet = TRUE))
  }
  relative = file.path(ghclass::get_repo_name(repo), path)
  peer_stage_check(local_root, relative)
  file = file.path(local_root, relative)
  if (!file.exists(file)) return(NULL)
  readr::read_file(file)
}

peer_parse_scores = function(contents) {
  lines = strsplit(contents, "\r?\n")[[1]]
  delimiters = which(trimws(lines) %in% c("---", "..."))
  if (length(delimiters) < 2 || delimiters[1] != 1 || delimiters[2] <= 2) {
    cli::cli_abort("Missing YAML header.")
  }
  header = paste(lines[2:(delimiters[2] - 1)], collapse = "\n")
  params = yaml::yaml.load(header, eval.expr = FALSE)[["params"]]
  if (!length(params) || is.null(names(params))) cli::cli_abort("Missing score fields.")
  purrr::map_chr(params, function(value) {
    if (is.null(value)) return(NA_character_)
    if (!is.atomic(value) || length(value) != 1) cli::cli_abort("Expected one score per field.")
    if (trimws(value) %in% c("", "INSERT SCORE", "[INSERT SCORE]")) return(NA_character_)
    as.character(value)
  })
}
