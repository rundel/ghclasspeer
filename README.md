# ghclasspeer

<!-- badges: start -->
[![R-CMD-check](https://github.com/rundel/ghclasspeer/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/rundel/ghclasspeer/actions/workflows/R-CMD-check.yaml)
<!-- badges: end -->

> **Experimental.** The package has offline tests and simulated GitHub tests. A full cycle in a live course still needs validation.

`ghclasspeer` extends [ghclass](https://github.com/rundel/ghclass) with tools for setting up, distributing, collecting, and scoring peer review assignments for courses hosted on GitHub.

## Installation

```r
# install.packages("remotes")
remotes::install_github("rundel/ghclasspeer")
```

Use the development version of `ghclass` (0.4.2.9000 or later). The package declares `rundel/ghclass` as its remote dependency.

## Usage

A typical peer review cycle uses these exported functions in roughly this order:

1. `peer_roster_create()` — generate a roster file with randomized author/reviewer assignments.
2. `peer_init()` — create review repositories on GitHub and apply review labels.
3. `peer_assign()` — distribute author files to reviewers and open review issues.
4. `peer_file_add_aut()` / `peer_file_add_rev()` — push additional files (e.g. rating or review forms) into author or reviewer repos.
5. `peer_form_create_review()` / `peer_form_create_rating()` — generate blank Rmd feedback forms.
6. `peer_return()` — return completed review feedback to authors and open rating issues.
7. `peer_score_review()` / `peer_score_rating()` — collect scores from completed forms into a CSV.

## Authentication

The GitHub API uses the development version of `ghclass`. Without a
`GITHUB_PAT` override, it calls `gh::gh_token()`, which supports the Git
credential store. Use `gitcreds::gitcreds_set()` interactively and verify
access with `ghclass::github_test_token()`. You can leave `GITHUB_PAT`
unset in `.Renviron`. Keep tokens out of scripts, logs and issue reports.

Cloning and pushing also require Git access to the private repositories.
Local staging and scoring from existing snapshots work offline.

## Preview local distribution

With assignment folders such as `snapshots/hw1-alice/`, preview each copy
before creating a separate set of reviewer folders.

```r
plan = ghclasspeer::peer_stage(
  "course", "roster.csv", path = c("work.R", "data/input.csv"),
  local_root = "snapshots", output_dir = "review-packets",
  prefix = "hw1-", local_path_review = "review.Rmd"
)
table(plan$status)
```

Repeat with `preview = FALSE` to copy. To stage feedback, set
`step = "return"`, use the completed reviewer folders as `local_root`,
and supply `form_review = "review.Rmd"` in place of `local_path_review`.
Choose a separate output directory for authors. Keep the plan private.
Staging never publishes files or creates issues.

## Score existing local folders

Roster and form generation run offline. To collect scores offline too, point
`local_root` at a directory with one folder per repository. For example, if
Bob reviews `aut1` for Alice as `rev1`, the two relevant files would be
`hw1-review-bob/aut1/review.Rmd` and `hw1-alice/rev1/rating.Rmd`.

```r
reviews = ghclasspeer::peer_score_review(
  "course", "roster.csv", "review.Rmd", prefix = "hw1-",
  local_root = "snapshots", write_csv = FALSE
)
ratings = ghclasspeer::peer_score_rating(
  "course", "roster.csv", "rating.Rmd", prefix = "hw1-",
  local_root = "snapshots", write_csv = FALSE
)
```

Local scoring reads the files as they are on disk. It never refreshes folders
or falls back to GitHub. Keep snapshots and results private. See the
[review notes](REVIEW.md) for limitations and proposed next steps.

## License

GPL (>= 3)
