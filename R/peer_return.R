#' Return peer feedback to authors
#'
#' `peer_return()` returns the review files from reviewers' review repositories to authors' repositories. The function i) adds empty rating form (if specified via `local_path_rating`), ii) moves completed review (if specified via `form_review`) from reviewer to author, iii) moves assignment files from reviewer to author (if specified via `path` and changed by reviewer), and iv) opens an issue on authors' repositories informing them about the added files.
#'
#' The API transfer path reads regular files up to 1 MiB (1,048,576 bytes)
#' and checks decoded byte counts before uploading them. For larger files,
#' use [peer_sync()], [peer_stage()] and [peer_publish()]. An error can leave
#' files from earlier transfers in place.
#'
#' @param org Character. Name of GitHub Organization.
#' @param roster Character. Data frame or file path of roster file with author-reviewer assignments. Must contain a column `user` with GitHub user names of authors, a column `user_random` with randomized tokens for user names, and one or more `rev*` columns that specify review assignments as values of the vector `user_random`.
#' @param path Character. File name or vector of file names to be included. Cannot be left empty. Explicitly selected hidden files are shared with a warning.
#' @param form_review Character. File name of reviewer feedback form (must be .Rmd document). If `NULL`, no review form will be moved back to authors' repositories.
#' @param local_path_rating Character. Local file path of rating feedback form to be added (must be .Rmd document), defaults to `NULL`. If `NULL`, no rating form will be added to authors' repositories.
#' @param double_blind Logical. Specifies whether review is conducted double-blind (i.e. neither reviewer nor author can identify each other), or single-blind (i.e. authors remain anonymous but reviewer identities are revealed). If `double_blind = TRUE`, reviewer folders are identified by reviewer slots such as `rev1`. If `double_blind = FALSE`, reviewer folders are identified by the original user names. Defaults to `TRUE`.
#' @param prefix Character. Common repository name prefix.
#' @param suffix Character. Common repository name suffix.
#' @param message Character. Commit message, defaults to a message describing the file.
#' @param branch Character. Name of branch the file should be committed to. If `NULL` (the default), the repository's default branch is used.
#' @param overwrite Logical. Whether existing files in authors' repositories should be overwritten, defaults to `FALSE`.
#'
#' @param resume Logical. Retry an interrupted run with the same roster, files
#'   and branch. Use only for repositories dedicated to this assignment.
#'   A matching open or closed workflow issue skips the entire destination.
#'   For remaining destinations, verify existing files against the intended
#'   content before notifying students. Stop on conflicts or unreadable files.
#'   If a return stopped after the baseline commit, a matching baseline
#'   permits writing the remaining edits. Previously delivered edits link
#'   to the file because the original edit commit is unknown.
#'   This requires extra GitHub reads and cannot be combined with `overwrite`.
#'
#' @param strip_author Match the setting used by [peer_assign()] when
#'   reconstructing the baseline. This uses the current author submission.
#'   If authors might edit their work after distribution, use [peer_stage()]
#'   and [peer_publish()] to retain the exact distributed baseline.
#'
#' @param strip_score If `TRUE`, remove the entire top-level YAML `params`
#'   field from returned review forms only. The reviewer's R Markdown file
#'   remains available for scoring. The default `FALSE` shares those scores.
#'   Inspect prose, linked files and other metadata for scores before sharing.
#'
#' @param prefer_markdown If `TRUE`, return a sibling `.md` file instead of
#'   the reviewer's `.Rmd` when the companion is at least as recent. Each
#'   available pair requires two latest-commit lookups on GitHub. Local
#'   staging uses modification times, which can change during checkout.
#'   Missing or older companions and unknown timestamps fall back to the
#'   R Markdown source. `strip_score = TRUE` always uses the redacted source.
#'   No code is run and no assets are copied automatically. Check freshness,
#'   relative links, images and identifying text yourself. Continue to score
#'   the original `.Rmd` with [peer_score_review()].
#'
#' @details Use the original roster and file names throughout the cycle.
#'   The instructor guide walks through a sample task with `work.Rmd`,
#'   `review.Rmd` and `rating.Rmd`. Resolve conflicting edits privately before
#'   retrying. Changing the score setting cannot remove earlier copies from
#'   repository history.
#'
#' @examples
#' \dontrun{
#' peer_return(org = "ghclass-test",
#' roster = "hw2_roster_seed12345.csv",
#' path = c("hw2_task.Rmd", "iris_data.csv"),
#' form_review = "hw2_review.Rmd",
#' local_path_rating = "./hw2/hw2_rating.Rmd",
#' prefix = "hw2-")
#' }
#'
#' @family peer review functions
#'
#' @export
#'
peer_return = function(org, roster, path, form_review = NULL, local_path_rating = NULL, double_blind = TRUE,
                       prefix = "", suffix = "", message = NULL, branch = NULL, overwrite = FALSE,
                       resume = FALSE, strip_author = TRUE, strip_score = FALSE,
                       prefer_markdown = FALSE) {
  ghclass::arg_is_chr(path)
  ghclass::arg_is_chr_scalar(org, prefix, suffix)
  ghclass::arg_is_chr_scalar(message, form_review, local_path_rating, branch, allow_null = TRUE)
  ghclass::arg_is_lgl_scalar(strip_author, overwrite, resume, double_blind, strip_score,
                            prefer_markdown)
  companion = peer_companion(form_review, path, prefer_markdown, strip_score)

  peer_check_paths(path)
  if (!is.null(form_review)) peer_check_paths(form_review)
  tags = format_rev(prefix, suffix)
  rdf = peer_roster_expand(org, roster, prefix, suffix, tags$prefix_review, tags$suffix_review)
  rating = peer_local_form(local_path_rating)
  if (anyDuplicated(c(unique(path), form_review, names(rating)))) {
    cli::cli_abort("Assignment, review and rating files must have distinct paths.")
  }
  peer_warn_hidden(c(path, form_review, names(rating)))
  title = "Returning review"
  if (resume) {
    pending = peer_pending_repos(rdf$repo_aut, title, "rating", overwrite)
    if (!length(pending)) return(invisible(NULL))
    rdf = rdf[rdf$repo_aut %in% pending, ]
  }
  sources = peer_files(rdf$repo_rev_review, branch)
  out = purrr::map_dfr(unique(rdf$repo_aut), function(repo) {
    rows = rdf[rdf$repo_aut == repo, ]
    files = ghclass::repo_files(repo, branch = branch)
    originals = peer_download(repo, files, path, branch, strict = resume)
    originals = peer_submission(originals, repo, strip_author)
    purrr::map_dfr(seq_len(nrow(rows)), function(i) {
      source = rows$repo_rev_review[i]
      folder = if (double_blind) rows$rev_no[i] else rows$rev[i]
      source_files = sources[[source]]
      author = rows$aut_random[i]
      display = peer_remote_display(source, source_files, author, branch, form_review, companion)
      # Matching blob IDs let us reuse the author's bytes without a second download.
      paths = names(originals)
      original_sha = files[["sha"]][match(paths, files[["path"]])]
      review_sha = source_files[["sha"]][match(paste0(author, "/", paths), source_files[["path"]])]
      same = paths[which(original_sha == review_sha)]
      feedback = c(originals[same], peer_download(
        source, source_files, c(setdiff(paths, same), display), branch, author, strict = resume
      ))
      if (!length(feedback)) return(NULL)
      if (strip_score && form_review %in% names(feedback)) {
        feedback[[form_review]] = peer_without_fields(
          feedback[[form_review]], file.path(source, author, form_review), "params"
        )
      }
      edits = peer_upload(repo, files, folder, feedback[intersect(names(feedback), path)],
                          "assignment", message, branch, overwrite, originals, resume)
      review = peer_upload(repo, files, folder, feedback[intersect(names(feedback), display)],
                           "review", message, branch, overwrite, resume = resume)
      blank = peer_upload(repo, files, folder, rating, "rating", message, branch,
                          overwrite, resume = resume)
      rbind(edits, review, blank)
    })
  })

  contact = if ("contact" %in% names(rdf)) rdf$contact else rdf$aut
  assignees = stats::setNames(contact, rdf$repo_aut)
  peer_issue_create(out, title, "rating", assignees, branch)
}
