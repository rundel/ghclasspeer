#' Collect scores from rating forms
#'
#' The `peer_score_rating()` function collects score information from the YAML of a rating form within authors' repositories. It outputs a new .csv file, with rows specifying individual question scores for each student.
#'
#' @param org Character. Name of the GitHub organization.
#' @param roster Character. Data frame or file path of roster file with author-reviewer assignments. Must contain a column `user` with GitHub user names of authors, a column `user_random` with randomized tokens for user names, and one or more `rev*` columns that specify review assignments as values of the vector `user_random`.
#' @param form_rating Character. File name of rating feedback form (must be .Rmd document).
#' @param double_blind Logical. Specifies whether review is conducted double-blind (i.e. neither reviewer nor author can identify each other), or single-blind (i.e. authors remain anonymous but reviewer identities are revealed). If `double_blind = TRUE`, reviewer folders are identified by reviewer slots such as `rev1`. If `double_blind = FALSE`, reviewer folders are identified by the original user names. Defaults to `TRUE`.
#' @param prefix Character. Common repository name prefix.
#' @param suffix Character. Common repository name suffix.
#' @param write_csv Logical. Whether the scored roster should be saved to a `.csv` file in the current working directory, defaults to TRUE.
#'
#' @param local_root Optional directory containing repository folders by name,
#'   without the organization. Reads only local files when supplied.
#' @inheritParams peer_score_review
#' @param layout With `"wide"`, each reviewer must appear at most once in
#'   each reviewer column. Use `"long"` for custom rosters where a reviewer
#'   can occupy the same slot for multiple authors.
#' @return A data frame, invisibly when written to CSV. Wide output adds text
#'   columns such as `rev1_c1` to each reviewer's roster row. Long output has
#'   one row per pairing with the reviewer's `user`, the author's anonymized
#'   `author_id`, reviewer slot `rev_no`, and text scores `c1`, `c2`, etc.
#'   Missing forms generate warnings. Unfilled scores are `NA`.
#'
#' @examples
#' \dontrun{
#' peer_score_rating(
#' org = "ghclass-test",
#' roster = "hw2_roster_seed12345.csv",
#' form_rating = "hw2_rating.Rmd",
#' double_blind = TRUE,
#' prefix = prefix)
#' }
#'
#' @family peer review functions
#'
#' @export
#'
peer_score_rating = function(org, roster, form_rating, double_blind = TRUE,
                             prefix = "", suffix = "", write_csv = TRUE,
                             local_root = NULL, template = NULL, rubric = NULL,
                             layout = c("wide", "long"), branch = NULL) {
  peer_scores(org, roster, form_rating, prefix, suffix, write_csv, local_root,
              rating = TRUE, double_blind = double_blind, template = template,
              rubric = rubric, layout = match.arg(layout), branch = branch)
}
