#' Preview or stage local peer review files
#'
#' Maps selected files from existing repository snapshots to a separate private
#' directory. This does not synchronize repositories or create issues. Keep
#' the returned manifest private because it connects authors and reviewers.
#'
#' @inheritParams peer_assign
#' @inheritParams peer_return
#' @param path Explicit relative assignment file paths. Nested paths are allowed.
#'   Explicitly selected hidden files are included with a warning.
#' @param local_root Directory containing snapshots named after each repository.
#' @param output_dir Separate destination directory. Its parent must exist.
#' @param step Use `"assign"` for author submissions or `"return"` for feedback.
#' @param preview If `TRUE`, only report the plan. If `FALSE`, copy missing
#'   destinations after checking all rows. Existing files are never overwritten.
#' @return A tibble with the source, relative destination, source and destination
#'   checksums, and status for each file. `input_md5` is the original checksum.
#'   `source_md5` identifies the bytes selected for distribution after any
#'   metadata removal. `redacted` flags modified copies. Author fields are
#'   checked on assignment only. Status is `missing` for an absent
#'   source, `conflict` for a different destination, `unchanged` for identical
#'   files, `new` for proposed copies and `copied` for completed copies.
#' @export
peer_stage = function(org, roster, path, local_root, output_dir,
                      step = c("assign", "return"), prefix = "", suffix = "",
                      local_path_review = NULL, form_review = NULL,
                      local_path_rating = NULL, double_blind = TRUE, preview = TRUE,
                      strip_author = TRUE, strip_score = FALSE, prefer_markdown = FALSE) {
  step = match.arg(step)
  ghclass::arg_is_chr_scalar(org, prefix, suffix, local_root, output_dir)
  ghclass::arg_is_chr_scalar(local_path_review, form_review, local_path_rating, allow_null = TRUE)
  ghclass::arg_is_lgl_scalar(preview, double_blind, strip_author, strip_score, prefer_markdown)
  ghclass::arg_is_chr(path, allow_empty = FALSE)
  if ((step == "assign" && (!is.null(form_review) || !is.null(local_path_rating))) ||
      (step == "return" && !is.null(local_path_review))) {
    cli::cli_abort("Supply only the forms used for the selected step.")
  }
  companion = peer_companion(form_review, path, prefer_markdown, strip_score)
  blank = if (step == "assign") local_path_review else local_path_rating
  if (any(tolower(fs::path_ext(c(blank, form_review))) != "rmd")) {
    cli::cli_abort("Expected R Markdown forms.")
  }
  if (!dir.exists(local_root) || !dir.exists(dirname(output_dir))) {
    cli::cli_abort("The snapshot directory and the parent of the output directory must exist.")
  }
  root = fs::path_real(local_root)
  dest = file.path(fs::path_real(dirname(output_dir)), basename(output_dir))
  if (basename(dest) %in% c("", ".", "..") || fs::is_link(dest) ||
      fs::path_has_parent(dest, root) || fs::path_has_parent(root, dest)) {
    cli::cli_abort("Use a separate output directory outside the snapshots.")
  }

  tags = format_rev(prefix, suffix)
  rows = peer_roster_expand(org, roster, prefix, suffix, tags$prefix_review, tags$suffix_review)
  authors = ghclass::get_repo_name(rows$repo_aut)
  reviews = ghclass::get_repo_name(rows$repo_rev_review)
  if (step == "assign") {
    from = authors
    to = file.path(reviews, rows$aut_random)
  } else {
    from = file.path(reviews, rows$aut_random)
    to = file.path(authors, if (double_blind) rows$rev_no else rows$rev)
  }
  paths = c(path, form_review)
  sources = file.path(rep(from, each = length(paths)), rep(paths, times = length(from)))
  targets = file.path(rep(to, each = length(paths)), rep(paths, times = length(to)))
  peer_stage_check(root, sources)
  if (!is.null(companion)) {
    rendered = file.path(from, companion)
    peer_stage_check(root, rendered)
    review = seq.int(length(paths), length(sources), by = length(paths))
    newer = file.mtime(file.path(root, rendered)) >= file.mtime(file.path(root, sources[review]))
    use = which(newer)
    sources[review[use]] = rendered[use]
    targets[review[use]] = file.path(to, companion)[use]
  }
  relative = sources
  if (!is.null(blank)) targets = c(targets, file.path(to, basename(blank)))
  if (anyDuplicated(tolower(targets))) cli::cli_abort("Duplicate staging destinations.")
  if (any(tolower(dirname(targets)) %in% tolower(targets))) {
    cli::cli_abort("A staging destination cannot be both a file and a directory.")
  }
  peer_stage_check(dest, targets)
  peer_warn_hidden(c(paths, if (!is.null(blank)) basename(blank)))
  sources = file.path(root, sources)
  if (!is.null(blank)) {
    if (fs::is_link(blank) || !fs::is_file(blank)) cli::cli_abort("Invalid form {.file {blank}}.")
    sources = c(sources, rep(as.character(fs::path_real(blank)), length(to)))
  }

  files = file.path(dest, targets)
  hashes = function(x) {
    unique_paths = unique(x[file.exists(x)])
    sums = tools::md5sum(unique_paths)
    if (anyNA(sums)) cli::cli_abort("Cannot read all staging files.")
    unname(sums[match(x, unique_paths)])
  }
  category = c(rep(c(rep("assignment", length(path)), rep("review", length(form_review))),
                     nrow(rows)), rep(if (step == "assign") "review" else "rating",
                                      length(blank) * nrow(rows)))
  input = hashes(sources)
  copies = sources
  if (step == "assign" || strip_score) {
    assignment = step == "assign"
    fields = if (assignment) c("author", "authors") else "params"
    candidates = !is.na(input) & if (assignment) {
      category == "assignment" & tolower(fs::path_ext(sources)) %in% c("rmd", "qmd")
    } else {
      category == "review"
    }
    scratch = withr::local_tempdir()
    for (source in unique(sources[candidates])) {
      original = ghclass::read_bin_file(source)
      value = peer_without_fields(original, source, fields, !assignment || strip_author)
      if (!identical(value, original)) {
        file = tempfile(tmpdir = scratch)
        writeBin(value, file)
        copies[candidates & sources == source] = file
      }
    }
  }
  src = input
  redacted = copies != sources
  if (any(redacted)) src[redacted] = hashes(copies[redacted])
  dst = hashes(files)
  status = ifelse(is.na(src), "missing", ifelse(is.na(dst), "new",
                  ifelse(src == dst, "unchanged", "conflict")))
  if (!preview) {
    if (any(status %in% c("missing", "conflict"))) {
      cli::cli_abort("Missing sources or conflicts. Inspect the preview before copying.")
    }
    copy = which(status == "new")
    if (length(copy)) {
      fs::dir_create(unique(dirname(files[copy])), mode = "0700")
      fs::file_copy(copies[copy], files[copy], overwrite = FALSE)
      dst[copy] = hashes(files[copy])
      if (any(src[copy] != dst[copy])) cli::cli_abort("A staged file differs from its source.")
      status[copy] = "copied"
    }
  }
  manifest = tibble::tibble(source = sources, destination = targets, source_md5 = src,
                            destination_md5 = dst, status = status,
                            input_md5 = input, redacted = redacted)
  if (!preview) {
    contact = if ("contact" %in% names(rows)) rows$contact else rows$aut
    assignee = if (step == "assign") rows$rev else contact
    routing = list(org = org, root = dest, step = step, category = category,
                   recipient = c(rep(assignee, each = length(paths)), rep(assignee, length(blank))),
                   pairing = digest::digest(rows),
                   relative = c(relative, rep(NA_character_, length(blank) * nrow(rows))))
    attr(manifest, "publication") = routing
    attr(manifest, "fingerprint") = digest::digest(list(targets, src, routing), algo = "sha256")
  }
  manifest
}

peer_stage_check = function(root, paths) {
  if (any(grepl("(^|/)([.]{1,2}|[.]git|)(/|$)|[:\\\\]", paths, ignore.case = TRUE))) {
    cli::cli_abort("Use safe relative paths without repository metadata.")
  }
  files = unique(file.path(root, paths))
  parents = unique(dirname(files))
  while (length(parents)) {
    if (any(fs::is_link(parents) | (file.exists(parents) & !dir.exists(parents)))) {
      cli::cli_abort("Expected ordinary directories without symbolic links.")
    }
    next_parents = parents[parents != root]
    if (any(dirname(next_parents) == next_parents)) cli::cli_abort("Invalid staging root.")
    parents = unique(dirname(next_parents))
  }
  if (any(fs::is_link(files) | (file.exists(files) & !fs::is_file(files)))) {
    cli::cli_abort("Expected regular files without symbolic links.")
  }
}
