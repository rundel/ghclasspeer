#' Share aggregate author ratings with reviewers
#'
#' Preview mean ratings for each reviewer. With `preview = FALSE`, post one
#' issue per eligible reviewer in their private review repository. Scores
#' come from [peer_score_rating()] in long format, including for custom
#' rosters where a reviewer occupies the same slot for multiple authors.
#'
#' @inheritParams peer_score_rating
#' @param local_root Optional snapshot directory with one folder per repository.
#'   With this argument, ratings are read from disk. Delivery still uses GitHub.
#' @param template Path to the instructor's blank rating form. Use the
#'   categories supported by [peer_form_create_rating()].
#' @param rubric Inclusive score limits used when collecting ratings.
#'   Defaults to the standard 1 to 4 scale. Supply a pair or one named pair
#'   per category for a custom scale.
#' @param min_ratings Minimum number of distinct authors with a completed
#'   score in a category to share its mean. Must be at least two.
#' @param preview If `TRUE`, return the proposed summaries without posting.
#'   With `local_root`, preview is fully offline. Sending always requires
#'   GitHub access, even if the forms are local.
#'
#' @details
#' Use dedicated review repositories for each assignment. Before sending,
#' check who can read each repository and inspect the preview. Even averages
#' can disclose information in small groups. Raise `min_ratings` as needed.
#' The issue omits individual ratings, comments, author names and slots.
#' Categories below the threshold are omitted entirely.
#'
#' Sending checks that the destination repositories are private. It looks
#' for a marker in open and closed issues to prevent duplicate notifications
#' after interrupted runs. Keep the marker intact. An existing summary is
#' never revised. A changed message stops delivery for inspection. Run one
#' delivery at a time after the rating deadline.
#'
#' @return A tibble with the reviewer login, destination repository, proposed
#'   message and issue number. Missing messages indicate withheld summaries.
#'   Issue numbers are missing in previews and for withheld summaries.
#'
#' @examples
#' \dontrun{
#' plan = peer_return_rating("course", "roster.csv", "rating.Rmd",
#'                           template = "blank.Rmd", prefix = "hw1-",
#'                           local_root = "snapshots")
#' print(plan$body)
#' # After checking repository access and the proposed summaries
#' peer_return_rating("course", "roster.csv", "rating.Rmd",
#'                    template = "blank.Rmd", prefix = "hw1-",
#'                    local_root = "snapshots", preview = FALSE)
#' }
#' @export
peer_return_rating = function(org, roster, form_rating, template, double_blind = TRUE,
                              prefix = "", suffix = "", local_root = NULL,
                              rubric = c(1, 4), branch = NULL, min_ratings = 2,
                              preview = TRUE) {
  ghclass::arg_is_lgl_scalar(preview)
  ghclass::arg_is_pos_int_scalar(min_ratings)
  ghclass::arg_is_chr_scalar(template)
  if (min_ratings < 2) cli::cli_abort("Require at least two ratings per category.")
  if (is.null(rubric)) cli::cli_abort("Specify numeric limits for the ratings.")
  fields = peer_score_fields(template, rubric)
  if (!all(fields %in% c("helpfulness", "accuracy", "fairness"))) {
    cli::cli_abort("Only helpfulness, accuracy and fairness ratings can be shared.")
  }

  roster = peer_roster_process(roster)
  ratings = peer_score_rating(
    org, roster, form_rating, double_blind, prefix, suffix, write_csv = FALSE,
    local_root = local_root, template = template, rubric = rubric,
    layout = "long", branch = branch
  )
  tags = format_rev(prefix, suffix)
  rows = peer_roster_expand(org, roster, prefix, suffix, tags$prefix_review, tags$suffix_review)
  users = unique(rows$rev)
  repos = rows$repo_rev_review[match(users, rows$rev)]
  body = purrr::map_chr(users, function(user) {
    sub = ratings[ratings$user == user, ]
    lines = character()
    for (i in seq_along(fields)) {
      scores = sub[[paste0("c", i)]]
      if (length(unique(sub$author_id[!is.na(scores)])) < min_ratings) next
      bounds = if (is.list(rubric)) rubric[[fields[i]]] else rubric
      average = mean(as.numeric(scores), na.rm = TRUE)
      lines = c(lines, sprintf("- %s %.2f (scale %s to %s)", fields[i], average, bounds[1], bounds[2]))
    }
    if (!length(lines)) return(NA_character_)
    paste(c("Average ratings of your peer feedback", "", lines), collapse = "\n")
  })
  plan = tibble::tibble(user = users, repo = repos, body = body, issue = NA_real_)
  if (preview) return(plan)

  eligible = which(!is.na(plan$body))
  for (repo in repos[eligible]) {
    details = ghclass::ghclass_api_v3_req(
      endpoint = "GET /repos/:owner/:repo", owner = ghclass::get_repo_owner(repo),
      repo = ghclass::get_repo_name(repo), max_wait = 0
    )
    if (!isTRUE(details$private) || !identical(tolower(details$full_name), tolower(repo)) ||
        (!is.null(details$visibility) && !identical(details$visibility, "private"))) {
      cli::cli_abort("Could not verify the private review repository {.val {repo}}.")
    }
  }
  for (i in eligible) {
    plan$issue[i] = peer_notify_once(
      repos[i], "<!-- ghclasspeer:rating:summary -->", "Your peer review ratings",
      body[i], character(), users[i], check_body = TRUE
    )
  }
  plan
}
