#' Assign file to reviewers
#'
#' `peer_assign` adds files from authors' repositories to review repositories. The function creates an issue on the reviewers' repositories informing them that the review files are available and creates links to the relevant documents.
#'
#' The API transfer path reads regular files up to 1 MiB (1,048,576 bytes)
#' and checks decoded byte counts before uploading them. For larger files,
#' use [peer_sync()], [peer_stage()] and [peer_publish()]. An error can leave
#' files from earlier transfers in place.
#'
#' @param org Character. Name of GitHub Organization.
#' @param roster Character. Data frame or file path of roster file with author-reviewer assignments. Must contain a column `user` with GitHub user names of authors, a column `user_random` with randomized tokens for user names, and one or more `rev*` columns that specify review assignments as values of the vector `user_random`.
#' @param path Optional character vector of file paths to share. By default,
#'   select only top-level files whose names do not begin with a dot and
#'   do not match `exclude_pattern`. Explicit paths bypass these filters.
#'   Hidden paths trigger a warning and are still shared when requested.
#' @param local_path_review Character. Local file path of review feedback form to be added (must be .Rmd document), defaults to `NULL`. If `NULL`, no review form will be added to reviewers' repositories.
#' @param prefix Character. Common repository name prefix.
#' @param suffix Character. Common repository name suffix.
#' @param exclude_pattern Character vector of filename globs to skip during
#'   automatic selection. Use `NULL` to include all nonhidden top-level files.
#' @param message Character. Commit message, defaults to a message describing the file.
#' @param branch Character. Name of branch the file should be committed to. If `NULL` (the default), the repository's default branch is used.
#' @param overwrite Logical. Whether existing files in reviewers' repositories should be overwritten, defaults to `FALSE`.
#'
#' @param resume Logical. Retry an interrupted run with the same roster, files
#'   and branch. Use only for repositories dedicated to this assignment.
#'   A matching open or closed workflow issue skips the entire destination.
#'   For remaining destinations, verify existing files against the intended
#'   content before notifying students. Stop on conflicts or unreadable files.
#'   This requires extra GitHub reads and cannot be combined with `overwrite`.
#'
#' @param strip_author Remove top-level `author` and `authors` fields from
#'   R Markdown and Quarto submission copies. Defaults to `TRUE`. Set to
#'   `FALSE` to retain those fields with a warning. A malformed or ambiguous
#'   YAML header can stop distribution. No student expressions are evaluated.
#'   Check filenames, prose, linked assets and other metadata separately.
#'   Use [peer_stage()] to preview changes before sharing files.
#'
#' @examples
#' \dontrun{
#' peer_assign(
#' org = "ghclass-test",
#' roster = "hw2_roster_seed12345.csv",
#' path = c("hw2_task.Rmd", "iris_data.csv"),
#' local_path_review = "hw2_review.Rmd",
#' prefix = "hw2-"
#' )
#' }
#'
#' @family peer review functions
#'
#' @export
#'
peer_assign = function(org, roster, path = NULL, local_path_review = NULL,
                       prefix = "", suffix = "",
                       exclude_pattern = c(".gitignore", ".Rhistory", "*.Rproj", "*.html", "*.md", "*.pdf"),
                       message = NULL, branch = NULL, overwrite = FALSE,
                       resume = FALSE, strip_author = TRUE) {

  ghclass::arg_is_chr_scalar(org, prefix, suffix)
  ghclass::arg_is_chr_scalar(local_path_review, message, branch, allow_null = TRUE)
  ghclass::arg_is_chr(path, allow_null = TRUE)
  if (!is.null(path)) peer_check_paths(path)
  ghclass::arg_is_lgl_scalar(strip_author, overwrite, resume)

  ghclass::arg_is_chr(exclude_pattern, allow_null = TRUE)
  tags = format_rev(prefix, suffix)
  rdf = peer_roster_expand(org, roster, prefix, suffix, tags$prefix_review, tags$suffix_review)
  form = peer_local_form(local_path_review)
  peer_warn_hidden(c(path, names(form)))
  title = "Assigning review"
  if (resume) {
    pending = peer_pending_repos(rdf$repo_rev_review, title, "review", overwrite)
    if (!length(pending)) return(invisible(NULL))
    rdf = rdf[rdf$repo_rev_review %in% pending, ]
  }
  targets = peer_files(rdf$repo_rev_review, branch)

  out = purrr::map_dfr(unique(rdf$repo_aut), function(repo) {
    rows = rdf[rdf$repo_aut == repo, ]
    files = ghclass::repo_files(repo, branch = branch)
    paths = if (is.null(path)) repo_files_select(files, exclude_pattern) else path
    if (any(paths %in% names(form))) cli::cli_abort("Review form conflicts with an assignment file.")
    if (resume && !length(paths)) cli::cli_abort("No assignment files found in {.val {repo}}.")
    content = peer_download(repo, files, paths, branch, strict = resume)
    if (!length(content)) return(NULL)
    content = peer_submission(content, repo, strip_author)
    folder = rows$aut_random[1]
    purrr::map_dfr(rows$repo_rev_review, function(target) {
      assignments = peer_upload(target, targets[[target]], folder, content,
                                "assignment", message, branch, overwrite, resume = resume)
      review = peer_upload(target, targets[[target]], folder, form,
                           "review", message, branch, overwrite, resume = resume)
      rbind(assignments, review)
    })
  })

  assignees = stats::setNames(rdf$rev, rdf$repo_rev_review)
  peer_issue_create(out, title, "review", assignees, branch)
}
