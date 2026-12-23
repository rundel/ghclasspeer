# ghclasspeer review and local workflow

Updated 2026-12-24 for 0.0.0.9000

**Pilot complete.** Roster creation, form generation, local assignment and return staging, and both score collectors can run without a GitHub token. Publishing, permissions, supplemental uploads and notifications still require GitHub. A private pilot verified synchronization and publishing with synthetic submissions.

## Issue branches and verification

Each number maps to a local branch named `issue-N`. Read each row from
left to right for the order to review dependent changes. The combined
branch is `peer-review-integration`. GitHub issue states are unchanged.

| Branch order | Outcome and follow-up |
| --- | --- |
| #13 → #10 → #9 → #12 → #6 → #15 | Preserve trailing zero bytes, validate download sizes, skip empty selections and exclude hidden files by default. Explicit hidden paths warn. Tests count requests and the benchmark models a course budget. Use local staging for files over 1 MiB. Earlier successful uploads can remain after a failure. |
| #11 → #5 → #14 | Strip top-level author fields in Rmd and Qmd assignment copies by default. On return, opt into removing YAML params or preferring an existing Markdown companion. Score removal takes precedence. Timestamps only approximate freshness. Inspect text, file names and rendered output for identifying details and scores. |
| #7 → #4 → #2 | Preserve directory names, print question limits and share mean ratings through private review repositories. Preview first. Each category needs at least two distinct authors. Review access and raise the minimum for small groups. |
| #1 → #16 | Confirm balanced rotations and support teams with individual reviewers. The first listed team member is the contact for shared return issues. Use long ratings for individual reviewers. |
| #3 | Verify history-free grouped publication via local Git. A separate Git Trees API implementation remains out of scope unless API-only grouped commits are needed. |
| #8 | Handle existing labels on reruns and report other creation failures. Verify against the target organization's permissions before a live course. |
| #17 | Exercise the development ghclass token fallback with mocks. Git transport credentials and a credential-store-only machine still need live verification. |

Offline integration tests passed 570 expectations with development ghclass.
A six-student simulation with three reviewers each, four files, half the
reviewers editing and one retry used 390 REST requests via the API and 26
with local staging and publishing. Scores, recipients and checksums agreed.
The platform checks and live pilot below predate these issue branches.

## Completed

- [x] Fixed two-person self-assignment and added checks for duplicate users, invalid reviewer IDs, self-reviews and overlapping repository names. CSV imports preserve leading zeros. The default roster output is `roster_seed<seed>.csv` in the working directory.
- [x] Fixed assignment without a review form or explicit branch. Automatic selection follows the documented top-level file rule. Specify nested paths explicitly. Transfers preserve binary contents and use the requested commit message.
- [x] Protected existing feedback when `overwrite = FALSE`. Return uses the newly written baseline's blob ID for the edit, and skips the extra download when the two source blobs match. Issues use assignees from the roster and are submitted together to let ghclass pace creation.
- [x] Fixed scoring from CSV paths and data frames, blank placeholders, and the undefined rating output filename. YAML expression evaluation is disabled. Local and remote reads share the same scoring code.
- [x] Added regression tests, updated help and added a [local example](README.md#score-existing-local-folders).
- [x] Added `peer_stage()` for local preview and copying in both directions. The private manifest records source paths, relative destinations, checksums and status. Missing inputs or conflicting files block the copy. Existing identical files are skipped.
- [x] Added optional template and range checks, long-format ratings, and remote branch selection for both score collectors. Supplemental uploads now report failures even with `verbose = FALSE`.
- [x] Added `resume = TRUE` to assignment and return. Tested interrupted uploads, failed notifications, conflicts, closed issues and a return interrupted after the baseline.
- [x] Refreshed the [instructor](vignettes/articles/peer.Rmd) and [student](vignettes/articles/peer_students.Rmd) guides. Replaced missing screenshots with worked examples, file trees and tables. Both guides rendered offline.
- [x] Switched the dependency to development ghclass, with `rundel/ghclass` in DESCRIPTION for remote installs. Local testing used a fresh install from `../ghclass`.

- [x] Added `peer_sync()` for initial clones and clean fast-forward updates, and `peer_publish()` for grouped commits, non-force pushes, confirmed issue delivery and restartable progress.
- [x] Completed a private two-role trial, compared simulated full cycles at 100 and 300 students, and checked the package on macOS and Linux.

## Stage files privately

Start with author folders such as `snapshots/hw1-alice/work.R`. Use a separate output directory for each step.

```r
stage_reviews = function(preview = TRUE) {
  ghclasspeer::peer_stage(
    "course", "roster.csv", "work.R", "snapshots", "review-packets",
    prefix = "hw1-", local_path_review = "review.Rmd", preview = preview
  )
}
plan = stage_reviews()
table(plan$status)
sent = stage_reviews(preview = FALSE)
```

Keep `sent` and the original packets in an instructor-only location. The manifest reveals identities. Retain the exact distributed bytes for comparison. Work from separate snapshots of completed reviews.

```r
feedback = ghclasspeer::peer_stage(
  "course", "roster.csv", "work.R", "completed-reviews", "author-packets",
  step = "return", prefix = "hw1-", form_review = "review.Rmd",
  local_path_rating = "rating.Rmd"
)
```

This last call previews the return. Repeat with `preview = FALSE` to copy. Staging copies final file contents only and never creates commits, issues or remote repositories. Repeating a preview checks current files again. The preview does not lock the inputs.

## Try local scoring

Keep a private snapshot directory for each assignment. Put repository folders directly inside it. Use a fresh copy for each collection deadline. Local scoring does not synchronize folders or check their age.

For example, Alice is `aut1` and Bob is her first reviewer. With prefix `hw1-`, Bob's review and Alice's rating go here.

```text
snapshots/
  hw1-review-bob/aut1/review.Rmd
  hw1-alice/rev1/rating.Rmd
```

Include the corresponding files for every other pairing. With `double_blind = FALSE`, use `hw1-alice/bob/rating.Rmd` instead.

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

Review scores go to the author and ratings go to the reviewer. Columns such as `rev1_q1` and `rev1_c1` follow the instructor template, then a named rubric, then the first readable form in order of precedence. Pass `template = "review.Rmd"` and `rubric = list(q1_score = c(0, 5), q2_score = c(0, 10))` for two questions. A single pair such as `rubric = c(1, 4)` applies inclusive bounds to every field. Validation allows decimals and retains scores as text. Use `layout = "long"` for ratings when a reviewer occupies the same slot for multiple authors. Missing files warn and leave empty scores. No readable forms, malformed headers or inconsistent field sets stop collection before CSV output. With the default `write_csv = TRUE`, the example writes `revscores-hw1.csv` and `autscores-hw1.csv` in the working directory. Repeated exports replace those files.

## API savings

For N students with R reviews each, both scoring passes together avoid 2 × N × R file requests when snapshots already exist. At 100 students and two reviews each, that saves 400 requests per full scoring run. Assignment now lists 2 × N repositories instead of N + N × R, saving another 100 listings in that example. These estimates count file reads and listings only. They exclude acquiring snapshots, pagination, retries, issue creation and writes. Uploads still scale with the number of files per pairing.

## Recovery

For a failed GitHub run, fix the cause and repeat the same call with `resume = TRUE`. Keep the original roster, source files, branch and dedicated assignment repositories. Recovery reads open and closed issues, skips repositories with a matching title and workflow opening, and checks existing bytes elsewhere. It can finish an interrupted feedback edit using its baseline. A conflicting file or an ambiguous same-title issue stops recovery. It cannot combine with `overwrite = TRUE`. A previously uploaded edit may link to the file because the original edit commit is unknown. Reusing the same repositories for a new assignment can cause false matches.

## Verification and measurements

- [x] Built the source archive and ran `R CMD check --no-manual` using R 4.6.2 and local ghclass 0.4.2.9000 on macOS. Status OK, 286 expectations passed without skips. Package indexes were unavailable during the dependency check. No CRAN ghclass build was used.
- [x] Simulated private repository creation, permissions, labels, branch selection, supplemental files, both anonymity settings, notification links and score collection through mocked requests. Compared local files byte for byte with simulated assignment and return uploads.
- [x] Ran `Rscript tools/benchmark-local.R` with two reviewers, a small text file, a 256-byte binary file, a review form and a rating form. Each run staged both directions and scored both forms. The script checked recipient mapping, checksums, expected scores and zero API requests. Both sizes completed without failures or retries.

| Students | Staged files | Empty output | Repeat run | Output bytes | API requests |
| ---: | ---: | ---: | ---: | ---: | ---: |
| 100 | 1,400 | 1.77 s | 1.36 s | 402,968 | 0 |
| 300 | 4,200 | 5.76 s | 5.91 s | 1,209,768 | 0 |

These are single observations on one Mac. Repeat runs verify existing files. Timings exclude snapshot acquisition and publishing. Byte totals measure file contents and exclude filesystem overhead.

## Synchronization and publication

Use a dedicated private directory. Keep a separate manifest and ledger for each step. The example uses an existing course with private author and review repositories, the same prefix on every call and an existing branch named `grading`. Omit `branch` for the default branch on new clones.

```r
sync_course = function() {
  ghclasspeer::peer_sync("course", "roster.csv", "copies",
                         prefix = "hw1-", branch = "grading")
}
sync_course()
sent = ghclasspeer::peer_stage(
  "course", "roster.csv", "work.R", "copies", "assignment-snapshot",
  prefix = "hw1-", local_path_review = "review.Rmd", preview = FALSE
)
saveRDS(sent, "assignment-manifest.rds")
ghclasspeer::peer_publish(sent, "copies", "assignment-progress.rds", branch = "grading")
```

Inspect the preview. Add `preview = FALSE` to the publication call to send the files. Each destination receives one assignment commit. Keep the original packets unchanged. At the review deadline, sync again before collecting scores or returning feedback.

```r
sync_course()
feedback = ghclasspeer::peer_stage(
  "course", "roster.csv", "work.R", "copies", "return-snapshot",
  step = "return", prefix = "hw1-", form_review = "review.Rmd",
  local_path_rating = "rating.Rmd", preview = FALSE
)
saveRDS(feedback, "return-manifest.rds")
ghclasspeer::peer_publish(
  feedback, "copies", "return-progress.rds",
  baseline = readRDS("assignment-manifest.rds"), branch = "grading"
)
```

Again, inspect the preview before setting `preview = FALSE`. The return first commits the original distributed bytes and then the feedback and forms. A single push delivers both commits. Only confirmed pushes can trigger issues. Use `notify = FALSE` to defer them, then rerun with the same ledger. The optional `assigned` vector limits who can be assigned an issue. Other repositories still get an unassigned issue.

### Recovery for local publishing

Rerun the same publication with the saved manifests and ledger. Do this before syncing again. The ledger records each repository's starting revision, latest commit, phase and issue number. The publisher checks the remote revision after an uncertain push and searches open and closed issues for a hidden publication marker before posting. On rate limits, wait for the limit to clear before retrying. Never share the ledger or manifest with students. A crash during a local write can leave a dirty checkout or lock directory. Inspect it and verify that no process is active before intervening. Avoid editing any of these files while publication is running.

## Live pilot

- [x] Created four private repositories in `ghclass-test` with prefix `peer-pilot-261223-b7f2-`. Used only `rundel` and a synthetic folder role. Verified owner push access. No collaborators were invited. The repositories remain available for inspection.
- [x] Confirmed six issues with the expected labels and rendered links on the non-default `grading` branch. Three issues were assigned to the owner and three were unassigned. Tested an intentional interruption after the first push, then reran twice without duplicate issues.
- [x] Tested both reviewer-number and named returns. Later author edits were absent from the returned review diff. Local and remote ratings agreed in both modes. A four-repository refresh with two changed checkouts took 9.79 seconds on one run.
- [x] Checked the synthetic assignment and review packets for personal identifiers. Folder names do not anonymize student content, metadata or commit history. Use one anonymity mode per real assignment. This pilot deliberately exercised both on the same artificial data.

### Live transfer timing

A second packet contained a 15,000-row synthetic CSV (355,682 bytes) and an R Markdown file (47 bytes). A fresh clone of all four private repositories took 7.575 seconds. Staging took 0.043 seconds. Publishing to two review repositories took 12.146 seconds with notifications disabled. Repeating the completed publication with the same ledger took 0.007 seconds. All four downloaded files matched their original bytes. This single run excludes preparing the source files and checking the downloads.

## Full cycle comparison

Run `Rscript tools/benchmark-cycle.R` for a reproducible simulation. Both paths use the same two reviewers per student, two files, forms, one reviewer edit and one failed final notification. Scores, file checksums and recipients matched. The initial local cycle includes clone, refresh, publication and scoring. Retries reuse the existing publication state.

| Students | API workflow requests | Local workflow REST requests | Retry requests, API / local | API / local elapsed | Local pushes |
| ---: | ---: | ---: | ---: | ---: | ---: |
| 100 | 3,518 | 402 | 118 / 2 | 11.35 / 7.31 s | 200 |
| 300 | 10,518 | 1,202 | 318 / 2 | 33.92 / 21.25 s | 600 |

This reduced simulated REST requests by about 89%. Git transport still requires network operations. At 300 students the simulation performed 600 clones, 600 checkout updates, 2,401 remote revision checks and 900 commits. Local workspace data used about 2.62 MB excluding repository history and filesystem overhead. Elapsed times exclude real network delays, setup, student edits and issue pacing. The simulation makes no prediction of live throughput.

## Platform checks and remaining work

- [x] macOS R 4.6.2, Linux x86-64 R 4.6.1, Linux ARM64 R 4.5.3 and Linux x86-64 R-devel (r90865) passed package checks using the local development source of ghclass. Each ran 286 expectations.
- [ ] Windows remains unverified. All three connected machines reported Linux and no Windows VM was available locally. No package branch was pushed for CI.
- [ ] A separate student account would be needed to test permission isolation from a student's perspective. This trial used only the owner's account.
- [ ] Course-scale throughput and issue throttling remain unverified. Network failures and rate limits were simulated. The pilot intentionally interrupted one notification without deliberately triggering a GitHub rate limit.

### Estimating API demand for a course (#15)

Run `Rscript tools/benchmark-cycle.R 30 2 4 4096 0.5 1000` from the package root
to simulate 30 students with two reviewers each, four submission files (one
script plus three 4096-byte binaries), half the reviewers editing the script,
and 1000 remaining requests. Omit the last argument to skip the budget check.
With no arguments the script compares 100 and 300 students.

Compare the per-phase totals to the budget available before starting. The
script checks scores, recipients and output checksums across workflows.
It assumes repositories already exist. Timings cover local computation and
filesystem work with mocked requests, excluding network latency, Git and
GitHub throttling. Leave headroom for setup, retries and other API clients.
