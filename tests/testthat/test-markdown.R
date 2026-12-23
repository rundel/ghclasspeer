display_roster = data.frame(user = c("amy", "ben"), user_random = c("aut1", "aut2"),
                            rev1 = c("aut2", "aut1"))

test_that("staging selects each current companion and keeps the scoring originals", {
  withr::local_dir(withr::local_tempdir())
  folders = c("in/ben-review/aut1", "in/amy-review/aut2")
  fs::dir_create(folders)
  for (dir in folders) {
    writeLines("work", file.path(dir, "work.R"))
    writeLines("---\nparams:\n  q1_score: 7\n---\n\n```{r}\nstop('do not run')\n```",
               file.path(dir, "review.Rmd"))
    Sys.setFileTime(file.path(dir, "review.Rmd"), as.POSIXct("2020-02-01"))
  }
  stage = function(strip = FALSE, preview = TRUE) {
    peer_stage("course", display_roster, "work.R", "in", "out", "return",
               form_review = "review.Rmd", prefer_markdown = TRUE,
               strip_score = strip, preview = preview)
  }
  expect_equal(sum(endsWith(stage()$destination, "review.Rmd")), 2)
  for (dir in folders) writeLines("Readable review", file.path(dir, "review.md"))
  Sys.setFileTime(file.path(folders[2], "review.md"), as.POSIXct("2020-01-01"))
  expect_equal(sum(endsWith(suppressMessages(stage(TRUE))$destination, "review.Rmd")), 2)
  sent = stage(preview = FALSE)
  expect_equal(readLines("out/amy/rev1/review.md"), "Readable review")
  expect_true(file.exists("out/ben/rev1/review.Rmd"))
  expect_false(file.exists("out/amy/rev1/review.Rmd"))
  expect_equal(attr(sent, "publication")$relative[2], "ben-review/aut1/review.md")
  scores = peer_score_review("course", display_roster, "review.Rmd", local_root = "in",
                             write_csv = FALSE)
  expect_identical(scores$rev1_q1, c("7", "7"))
  expect_error(peer_companion("review.Rmd", "review.md", TRUE, FALSE), "assignment file")
})

test_that("the API returns and links fresh Markdown, falling back without rendering", {
  times = character()
  writes = list()
  issues = list()
  local_mocked_bindings(
    ghclass_api_v3_req = function(endpoint, repo, path = NULL, ...) {
      args = list(...)
      if (endsWith(endpoint, "/commits")) {
        times <<- c(times, path)
        stopifnot(args$sha == "grading", args$limit == 1)
        date = if (endsWith(path, ".Rmd")) "2020-02-01" else "2020-03-01"
        if (path == "aut2/review.md") date = "2020-01-01"
        return(list(list(commit = list(committer = list(date = paste0(date, "T00:00:00Z"))))))
      }
      if (endsWith(endpoint, "/issues")) {
        issues[[repo]] <<- args$body
        return(list(number = 1))
      }
      if (is.null(path)) {
        paths = if (endsWith(repo, "-review")) {
          c("aut1/work.R", "aut1/review.Rmd", "aut1/review.md",
            "aut2/work.R", "aut2/review.Rmd", "aut2/review.md")
        } else "work.R"
        return(list(tree = lapply(paths, function(p) list(path = p, type = "blob", sha = "same"))))
      }
      if (startsWith(endpoint, "GET")) {
        bytes = charToRaw(basename(path))
        return(list(encoding = "base64", size = length(bytes), content = base64enc::base64encode(bytes)))
      }
      writes[[file.path(repo, path)]] <<- rawToChar(base64enc::base64decode(args$content))
      list(content = list(sha = "copy"), commit = list(sha = "sent"))
    }, .package = "ghclass"
  )
  suppressMessages(peer_return("course", display_roster, "work.R", form_review = "review.Rmd",
                               prefer_markdown = TRUE, branch = "grading"))
  expect_length(times, 4)
  expect_equal(writes[["amy/rev1/review.md"]], "review.md")
  expect_equal(writes[["ben/rev1/review.Rmd"]], "review.Rmd")
  expect_match(issues$amy, "/blob/grading/rev1/review.md", fixed = TRUE)
  expect_match(issues$ben, "/blob/grading/rev1/review.Rmd", fixed = TRUE)
  missing = tibble::tibble(path = "aut1/review.Rmd")
  expect_identical(peer_remote_display("org/ben", missing, "aut1", NULL, "review.Rmd", "review.md"),
                   "review.Rmd")
  expect_length(times, 4)
  expect_null(peer_companion("review.Rmd", "work.R", TRUE, TRUE))
})
