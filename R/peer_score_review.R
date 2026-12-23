#' Collect scores from review forms
#'
#' The `peer_score_review()` function collects score information from the YAML of a review form within reviewers' review repositories. It outputs a new .csv file, with rows specifying individual question scores for each student.
#'
#' @param org Character. Name of the GitHub organization.
#' @param roster Character. Data frame or file path of roster file with author-reviewer assignments. Must contain a column `user` with GitHub user names of authors, a column `user_random` with randomized tokens for user names, and one or more `rev*` columns that specify review assignments as values of the vector `user_random`.
#' @param form_review Character. File name of reviewer feedback form (must be .Rmd document).
#' @param prefix Character. Common repository name prefix.
#' @param suffix Character. Common repository name suffix.
#' @param write_csv Logical. Whether the scored roster should be saved to a `.csv` file in the current working directory, defaults to TRUE.
#'
#' @param branch Optional GitHub branch. Omit for local snapshots.
#' @param local_root Optional directory containing repository folders by name,
#'   without the organization. Reads only local files when supplied.
#' @param template Optional path to an instructor's local blank R Markdown form.
#'   Its YAML `params` determine the expected field names and their output order.
#' @param rubric Optional inclusive numeric limits for completed scores. Supply
#'   a pair such as `c(0, 10)` for all fields or a named list with one pair per
#'   YAML field, such as `list(q1_score = c(0, 5), q2_score = c(0, 10))`.
#'   Without a template, field order comes from the named list or, if absent,
#'   the first readable form. Invalid fields or scores stop collection before
#'   writing the CSV.
#' @return The roster with score columns, invisibly when written to CSV.
#'   Each author's scores are stored as text in columns such as `rev1_q1`.
#'   Missing forms generate warnings. Unfilled scores are `NA`.
#'
#' @examples
#' \dontrun{
#' peer_score_review(
#' org = "ghclass-test",
#' roster = "hw2_roster_seed12345.csv",
#' form_review = "hw2_review.Rmd",
#' prefix = prefix)
#' }
#'
#' @family peer review functions
#'
#' @export
#'
peer_score_review = function(org, roster, form_review, prefix = "", suffix = "", write_csv = TRUE,
                             local_root = NULL, template = NULL, rubric = NULL, branch = NULL) {
  peer_scores(org, roster, form_review, prefix, suffix, write_csv, local_root,
              rating = FALSE, double_blind = TRUE, template = template, rubric = rubric, branch = branch)
}
