# ghclasspeer 0.0.0.9000

* Assignment skips hidden files by default and removes R Markdown and Quarto author metadata from copies.
* API downloads preserve trailing zero bytes and reject oversized or inconsistent responses.
* Use `peer_roster_create_team()` for shared submissions and individual reviewers.
* Use `peer_return_rating()` to preview and share aggregate ratings.
* Forms accept output directories and review forms support per-question rubrics.
* Returned feedback supports `strip_score` and `prefer_markdown`.
* Repository setup distinguishes existing labels from errors.

* Both scoring functions accept `local_root` for offline collection.
* Score collection handles CSV rosters and blank fields and disables expression evaluation.
* Roster generation prevents self-review in two-person classes.
* Assignment and return reuse repository listings, preserve binary files and respect overwrite settings.

* Use the development version of `ghclass` from GitHub.
* Add `peer_stage()` to preview and copy assignment or feedback files offline.
* Add template, rubric and branch options for scoring and a long rating layout.
* Add `resume` to assignment and return for interrupted transfers and notifications.
* Switch `branch` defaults from `"master"` to `NULL` so calls fall through to the repository's default branch.
* Replace deprecated `purrr::cross2`, `purrr::map_df`, and `tidyr::gather`/`spread` with `tidyr::expand_grid`, `purrr::map_dfr`, and `tidyr::pivot_longer`/`pivot_wider`.
* Initial release. Lifts the peer review workflow from the `peer_review` branch of `ghclass` (`peer_init`, `peer_roster_create`, `peer_assign`, `peer_return`, `peer_file_add_aut`/`_rev`, `peer_form_create_review`/`_rating`, `peer_score_review`/`_rating`) into a sister package that imports `ghclass`.
