#' Assign individual reviewers to team submissions
#'
#' Supply one row per student via parallel `user` and `team` vectors. Each
#' team must already have an assignment repository named with its team slug
#' between the usual prefix and suffix. Use this roster with `peer_init()`
#' to create individual review repositories and with either transfer workflow.
#'
#' @param n_rev Number of different students to review each team.
#' @param user Unique GitHub logins. The first member listed for each team is
#'   the contact assigned to that team's single feedback issue.
#' @param team Repository slug for each student's team, without prefix or suffix.
#' @inheritParams peer_roster_create
#' @return A private roster with one row per team. `user` holds the team slug,
#'   `user_random` is the anonymous submission ID, `team_members` lists GitHub
#'   logins separated by commas and `rev1`, `rev2`, etc. hold individual
#'   reviewer logins. Keep this table private. Use `readr::write_csv()` to
#'   save it. Review scores belong to teams. Collect reviewer ratings using
#'   `peer_score_rating(layout = "long")`.
#' @details Reviewers never review their own team's work. Equal-size teams
#'   rotate through the other teams, distributing work evenly. For unequal
#'   teams the largest submissions are assigned first, favoring eligible
#'   students with fewer reviews. Equal loads may be impossible.
#' @examples
#' peer_roster_create_team(2, letters[1:6], rep(c("red", "green", "blue"), each = 2),
#'                         seed = 42)
#' @export
peer_roster_create_team = function(n_rev, user, team, seed = NULL) {
  ghclass::arg_is_pos_int_scalar(n_rev)
  ghclass::arg_is_pos_int_scalar(seed, allow_null = TRUE)
  ghclass::arg_is_chr(user, team)
  peer_check_users(user)
  if (length(user) != length(team) || any(grepl("[,[:space:]]", user)) ||
      any(!grepl("^[A-Za-z0-9._-]+$", team))) {
    cli::cli_abort("Supply one GitHub login and one repository slug per team member.")
  }
  groups = unique(team)
  peer_check_users(groups)
  members = split(user, factor(team, levels = groups))
  sizes = lengths(members)
  if (n_rev > length(user) - max(sizes)) {
    cli::cli_abort("Too few reviewers outside the largest team.")
  }
  if (is.null(seed)) seed = sample.int(1e6, 1)
  withr::with_seed(seed, {
    order = order(-sizes, stats::runif(length(groups)))
    members = members[order]
    groups = groups[order]
    n = length(groups)
    roster = tibble::tibble(
      user = groups, user_random = paste0("aut", sample.int(n)),
      team_members = vapply(members, paste, "", collapse = ",", USE.NAMES = FALSE)
    )
    if (length(unique(sizes)) == 1L) {
      pool = lapply(members, sample)
      rotations = sample.int(n - 1L)
      for (slot in seq_len(n_rev)) {
        # Each round uses every student once and changes their destination.
        round = (slot - 1L) %/% sizes[1]
        index = (slot - 1L) %% sizes[1] + 1L
        offset = rotations[(round + index - 1L) %% length(rotations) + 1L]
        donors = latin_square(offset + 1L, n)
        roster[[paste0("rev", slot)]] = vapply(pool[donors], "[[", "", index,
                                                USE.NAMES = FALSE)
      }
    } else {
      for (slot in seq_len(n_rev)) roster[[paste0("rev", slot)]] = rep(NA_character_, n)
      load = integer(length(user))
      for (i in seq_len(n)) {
        eligible = which(team != groups[i])
        ranked = order(load[eligible], stats::runif(length(eligible)))
        chosen = eligible[ranked[seq_len(n_rev)]]
        load[chosen] = load[chosen] + 1L
        for (slot in seq_len(n_rev)) {
          roster[[paste0("rev", slot)]][i] = user[chosen[slot]]
        }
      }
    }
    attr(roster, "seed") = seed
    peer_roster_process(roster)
  })
}

peer_team_members = function(roster) {
  if (!is.character(roster$team_members) || anyNA(roster$team_members) ||
      any(grepl("(^,|,$|,,)", roster$team_members))) {
    cli::cli_abort("List team members as comma-separated GitHub logins.")
  }
  members = lapply(strsplit(roster$team_members, ",", fixed = TRUE), trimws)
  if (any(lengths(members) == 0)) cli::cli_abort("Every team needs at least one member.")
  peer_check_users(unlist(members))
  members
}
