peer_form_output = function(text, fname, dir, write_rmd, overwrite) {
  ghclass::arg_is_lgl_scalar(write_rmd, overwrite)
  if (!write_rmd) return(text)
  ghclass::arg_is_chr_scalar(fname)
  ghclass::arg_is_chr_scalar(dir, allow_null = TRUE)
  if (is.null(dir)) {
    dir = dirname(fname)
  } else if (basename(fname) != fname) {
    cli::cli_abort("Supply a plain file name in {.arg fname} when using {.arg dir}.")
  }
  name = sub("[.]rmd$", "", basename(fname), ignore.case = TRUE)
  if (!nzchar(trimws(name)) || name %in% c(".", "..") || endsWith(fname, "/")) {
    cli::cli_abort("Supply a nonempty form file name.")
  }
  if (!dir.exists(dir)) cli::cli_abort("Form directory {.file {dir}} does not exist.")
  path = file.path(dir, paste0(gsub("[[:space:]]", "_", name), ".Rmd"))
  if (file.exists(path) && !overwrite) {
    cli::cli_alert_danger("File {.file {path}} already exists. Use {.code overwrite = TRUE} to replace it.")
    return(invisible(NULL))
  }
  cat(text, file = path)
  cli::cli_alert_success("Saved file {.file {path}}")
}

peer_form_limits = function(fields, rubric) {
  peer_score_fields(NULL, rubric, fields)
  purrr::map_chr(fields, function(field) {
    bounds = if (is.list(rubric)) rubric[[field]] else rubric
    paste0("[", bounds[1], " to ", bounds[2], " points]")
  })
}
