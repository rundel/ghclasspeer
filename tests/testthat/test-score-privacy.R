visibility_roster = data.frame(user = c("amy", "ben"), user_random = c("aut1", "aut2"),
                               rev1 = c("aut2", "aut1"))
visibility_review = "---\ntitle: Feedback\nparams:\n  q1_score: 9\n  q2_score: 8\n---\n\nGood job!\n"
visibility_copy = "---\ntitle: Feedback\n---\n\nGood job!\n"

test_that("local return hides scores without changing scoring inputs, assignments or blank forms", {
  withr::local_dir(withr::local_tempdir())
  writeLines(peer_form_create_rating(write_rmd = FALSE), "rating.Rmd")
  for (dir in c("in/ben-review/aut1", "in/amy-review/aut2")) {
    fs::dir_create(dir)
    writeBin(charToRaw(visibility_review), file.path(dir, "review.Rmd"))
    writeBin(charToRaw("---\nparams:\n  k: 3\n---\n"), file.path(dir, "work.Rmd"))
  }
  stage = function(strip) peer_stage(
    "org", visibility_roster, "work.Rmd", "in", "out", "return",
    form_review = "review.Rmd", local_path_rating = "rating.Rmd",
    preview = FALSE, strip_score = strip
  )
  result = suppressMessages(stage(TRUE))
  expect_identical(result$redacted, endsWith(result$destination, "/review.Rmd"))
  expect_identical(readr::read_file("out/amy/rev1/review.Rmd"), visibility_copy)
  expect_identical(readr::read_file("out/amy/rev1/rating.Rmd"), readr::read_file("rating.Rmd"))
  expect_error(stage(FALSE), "conflict")
  scores = peer_score_review("org", visibility_roster, "review.Rmd", local_root = "in",
                             write_csv = FALSE)
  expect_identical(scores$rev1_q1, c("9", "9"))
})

test_that("API return removes parameters only when requested", {
  sent = list()
  local_mocked_bindings(
    repo_files = function(...) tibble::tibble(),
    issue_create = function(...) list(),
    .package = "ghclass"
  )
  local_mocked_bindings(
    peer_download = function(repo, files, paths, branch, folder = NULL, ...) {
      if (is.null(folder)) return(list("work.R" = "work"))
      list("review.Rmd" = charToRaw(visibility_review), "work.R" = "work")
    },
    peer_repo_put_file = function(repo, path, value, ...) {
      if (endsWith(path, "review.Rmd")) sent[[length(sent) + 1L]] <<- rawToChar(value)
      list(result = list(content = list(sha = "copy"), commit = list(sha = "sent")))
    }
  )
  peer_return("org", visibility_roster, "work.R", form_review = "review.Rmd")
  suppressMessages(peer_return("org", visibility_roster, "work.R", form_review = "review.Rmd",
                               strip_score = TRUE))
  expect_identical(sent, as.list(rep(c(visibility_review, visibility_copy), each = 2L)))
  expect_error(peer_return("org", visibility_roster, "work.R", strip_score = TRUE), "review form")
  expect_error(peer_without_fields("---\nparams: [broken\n---", "review.Rmd", "params"), "malformed")
})
