# Reads roster file
peer_roster_process = function(roster) {
  UseMethod("peer_roster_process", roster)
}

#' @exportS3Method
peer_roster_process.default = function(roster) {
  ghclass::cli_stop("{.field roster} must be a data frame or a character path to a csv file.")
}

#' @exportS3Method
peer_roster_process.character = function(roster) {
  ghclass::arg_is_chr_scalar(roster)

  if (!fs::file_exists(roster))
    ghclass::cli_stop("Cannot locate file {.file {roster}}")

  df = readr::read_csv(roster, col_types = readr::cols(.default = "c"), na = "")
  peer_roster_process(df)
}

#' @exportS3Method
peer_roster_process.data.frame = function(roster) {
  roster = purrr::modify_if(roster, is.factor, as.character)
  roster = tibble::as_tibble(roster)

  # Checking if roster is in the right format

  if (!peer_roster_valid(roster)) {
    ghclass::cli_stop("Peer review roster did not have the expected format (please see {.fun peer_roster_create}'s documentation for details).")
  }

  peer_check_users(roster$user)
  ids = roster$user_random
  cols = grep("^rev[0-9]+$", names(roster), value = TRUE)
  if (!is.character(ids) || anyNA(ids) || any(!nzchar(trimws(ids))) ||
      anyDuplicated(tolower(ids)) || any(grepl("[/\\\\]", ids) | ids %in% c(".", ".."))) {
    ghclass::cli_stop("Each author needs a unique, nonempty folder name in {.field user_random}.")
  }
  reviewers = as.matrix(roster[cols])
  if ("team_members" %in% names(roster)) {
    members = peer_team_members(roster)
    if (any(!reviewers %in% unlist(members)) ||
        any(vapply(seq_along(members), function(i) {
          any(reviewers[i, ] %in% members[[i]]) || anyDuplicated(reviewers[i, ]) > 0
        }, logical(1)))) {
      cli::cli_abort("Assign distinct reviewers from other teams.")
    }
    return(roster)
  }
  if (any(!reviewers %in% ids) || any(reviewers == ids) ||
      any(apply(reviewers, 1, anyDuplicated) > 0)) {
    ghclass::cli_stop("Reviewers must be distinct roster IDs other than the author's own ID.")
  }
  roster
}

peer_check_users = function(user) {
  if (!is.character(user) || !length(user) || anyNA(user) || any(!nzchar(trimws(user))) ||
      anyDuplicated(tolower(user)) || any(grepl("[/\\\\]", user) | user %in% c(".", ".."))) {
    ghclass::cli_stop("Supply unique, nonempty GitHub user names.")
  }
}




# Checks whether necessary column names are present
peer_roster_valid = function(roster) {
  # Check user and user_random colnames
  req_cols = c("user", "user_random")
  missing = !req_cols %in% names(roster)

  if (any(missing))
    cli::cli_alert_danger("Roster must contain column{?s} {.val {req_cols[missing]}}")


  rev_cols = grepl("^rev[0-9]+$", names(roster))
  if (!any(rev_cols)) {
    cli::cli_alert_danger(
      "Roster must contain at least one column with a reviewer number (i.e. a column starting with {.val \"rev\"})."
    )
  }

  return(!(any(missing) | !any(rev_cols)))
}


# Expand roster to make mapping over repos easier
peer_roster_expand = function(org, roster, prefix = "", suffix = "",
                              prefix_review = "", suffix_review = "") {
  ghclass::arg_is_chr_scalar(org, prefix, suffix, prefix_review, suffix_review)

  rdf = peer_roster_process(roster)

  out = peer_roster_format_cols(org, rdf, prefix, suffix, prefix_review, suffix_review)

  out
}

peer_roster_format_cols = function(org, roster, prefix, suffix, prefix_review, suffix_review) {
  cols = grep("^rev[0-9]+$", names(roster), value = TRUE)
  rows = rep(seq_len(nrow(roster)), each = length(cols))
  reviewers = as.vector(t(as.matrix(roster[cols])))
  aut = roster$user[rows]
  team = "team_members" %in% names(roster)
  rev = if (team) reviewers else roster$user[match(reviewers, roster$user_random)]
  result = tibble::tibble(
    aut = aut,
    aut_random = roster$user_random[rows],
    repo_aut = paste0(org, "/", prefix, aut, suffix),
    rev = rev,
    rev_random = if (team) NA_character_ else reviewers,
    rev_no = rep(cols, nrow(roster)),
    repo_rev = paste0(org, "/", prefix, rev, suffix),
    repo_rev_review = paste0(org, "/", prefix_review, rev, suffix_review)
  )
  if (team) result$contact = vapply(peer_team_members(roster), "[[", "", 1L)[rows]
  if (any(tolower(result$repo_aut) %in% tolower(result$repo_rev_review))) {
    cli::cli_abort("Author and review repository names overlap. Choose a different prefix or suffix.")
  }
  result
}
