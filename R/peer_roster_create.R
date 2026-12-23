#' Create peer review roster
#'
#' `peer_roster_create` creates data frame of random assignments of author files to
#' reviewers. By default, the output is saved to a `.csv` file in the current working
#' directory with the random seed in the file name.
#'
#' @details The function shuffles students, then samples distinct nonzero
#'   rotations of that order (columns of a cyclic Latin square). Each student
#'   gives and receives exactly `n_rev` reviews, with distinct peers and no
#'   self-reviews. Independent runs can reuse a pairing across assignments.
#' @return A tibble with the login in `user`, the anonymous ID in `user_random`
#'   and one column of reviewer IDs per slot (`rev1`, `rev2`, ...).
#'
#' @param n_rev Numeric. Number of reviews per user. Must be larger than zero and smaller
#' than the number of users.
#' @param user Character. A vector of GitHub user names.
#' @param seed Numeric. Random seed for assignment, if not set a random seed will be chosen.
#' @param write_csv Logical. Whether the roster data frame should be written to a `.csv` file
#' in the current working directory, defaults to TRUE.
#' @param dir Character. Directory where the peer review roster will be written if `write_csv = TRUE`.
#'
#' @examples
#' \dontrun{
#' peer_roster_create(
#'   3,
#'   c("anya-ghclass", "bruno-ghclass",
#'     "celine-ghclass", "diego-ghclass"),
#'   dir = "hw2/"
#' )
#' }
#'
#' @family peer review functions
#'
#' @export
#'
peer_roster_create = function(n_rev, user, seed = NULL, write_csv = TRUE, dir = ".") {
  ghclass::arg_is_chr(user)
  ghclass::arg_is_chr_scalar(dir, allow_null = TRUE)
  ghclass::arg_is_pos_int_scalar(n_rev)
  ghclass::arg_is_pos_int_scalar(seed, allow_null = TRUE)
  ghclass::arg_is_lgl_scalar(write_csv)
  peer_check_users(user)

  if (!(length(user) > 1)) {
    ghclass::cli_stop("{.field user} must contain more than one user name.")
  }

  if (!(n_rev < length(user))) {
    ghclass::cli_stop("{.field n_rev} must be smaller than the number of users in {.field user}.")
  }

  if (write_csv) {
    if (is.null(dir)) {
      ghclass::cli_stop("No directory specified in {.field dir}.")
    } else if (!dir.exists(dir)) {
      ghclass::cli_stop("Directory {.val {dir}} does not exist.")
    }
  }

  if (is.null(seed)) {
    seed = sample.int(1e+06, 1L)
    ghclass::cli_warn("No seed was specified. Using randomly sampled seed {.val {seed}}")
  }

  withr::with_seed(seed, {
    j = sample.int(length(user) - 1L, n_rev) + 1L
    ids = sample.int(length(user))
  })

  res_df = tibble::tibble(user = user[order(ids)], user_random = paste0("aut", seq_along(user)))
  for (i in seq_along(j)) {
    res_df[[paste0("rev", i)]] = res_df$user_random[latin_square(j[i], length(user))]
  }
  attr(res_df, "seed") = seed
  attr(res_df, "username") = user

  if (write_csv) {
    fname = glue::glue("roster_seed{seed}.csv")
    readr::write_csv(res_df, glue::glue("{dir}/{fname}"))
    cli::cli_alert_success("Saved file {.val {fname}} to {.val {dir}}.")
  }
  res_df
}
