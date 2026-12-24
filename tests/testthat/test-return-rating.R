rating_fixture = function(env = parent.frame()) {
  root = withr::local_tempdir(.local_envir = env)
  template = file.path(root, "blank.Rmd")
  writeLines(peer_form_create_rating(c("accuracy", "fairness"), write_rmd = FALSE), template)
  roster = data.frame(user = c("amy", "ben", "cam", "dan", "eli"),
                      user_random = paste0("aut", 1:5),
                      rev1 = c("aut2", "aut1", "aut2", "aut1", "aut4"))
  for (i in seq_len(nrow(roster))) {
    dir = file.path(root, paste0("hw-", roster$user[i]), "rev1")
    dir.create(dir, recursive = TRUE)
    writeLines(c("---", "author: Private Name", "params:",
                 paste("  fairness:", c("4", "3", "[INSERT SCORE]", "1", "1")[i]),
                 paste("  accuracy:", c(3, 1, 4, 3, 2)[i]),
                 "---", "Private comments from the student"), file.path(dir, "rate.Rmd"))
  }
  function(...) peer_return_rating("org", roster, "rate.Rmd", template,
                                    prefix = "hw-", local_root = root, ...)
}

test_that("local preview hides identifying details and suppresses small categories", {
  run = rating_fixture()
  local_mocked_bindings(ghclass_api_v3_req = function(...) stop("unexpected request"),
                        .package = "ghclass")
  plan = run()
  expect_identical(plan$user, c("ben", "amy", "dan"))
  expect_identical(plan$repo, paste0("org/hw-review-", plan$user))
  expect_match(plan$body[1], "accuracy 3.50", fixed = TRUE)
  expect_false(grepl("fairness", plan$body[1]))
  expect_match(plan$body[2], "fairness 2.00", fixed = TRUE)
  expect_true(is.na(plan$body[3]))
  expect_false(any(grepl("amy|cam|dan|eli|ben|Private|aut[1-5]|rev1", plan$body)))
  expect_true(all(is.na(plan$issue)))
  expect_true(all(is.na(run(min_ratings = 3, preview = FALSE)$body)))
  expect_error(run(min_ratings = 1), "at least two")
  expect_error(run(rubric = c(1, 3)), "Invalid score")
  expect_error(run(rubric = NULL), "limits")
})

test_that("delivery verifies all private destinations before posting", {
  run = rating_fixture()
  writes = 0L
  local_mocked_bindings(
    ghclass_api_v3_req = function(endpoint, owner, repo, ...) {
      if (startsWith(endpoint, "POST")) writes <<- writes + 1L
      list(private = repo != "hw-review-amy", full_name = paste0(owner, "/", repo))
    }, .package = "ghclass"
  )
  expect_error(run(preview = FALSE), "private review repository")
  expect_equal(writes, 0)
})

test_that("a lost response and closed issues do not duplicate or revise summaries", {
  run = rating_fixture()
  issues = list()
  posts = character()
  local_mocked_bindings(
    ghclass_api_v3_req = function(endpoint, owner, repo, ...) {
      args = list(...)
      if (endpoint == "GET /repos/:owner/:repo") {
        return(list(private = TRUE, full_name = paste0(owner, "/", repo)))
      }
      if (startsWith(endpoint, "GET")) {
        expect_identical(args$state, "all")
        if (is.null(issues[[repo]])) return(list())
        return(issues[[repo]])
      }
      expect_identical(as.character(args$assignees), sub("hw-review-", "", repo))
      expect_false(grepl("aut[1-5]|rev1|Private|amy|ben|cam|dan|eli", args$body))
      posts <<- c(posts, repo)
      id = length(posts)
      issues[[repo]] <<- list(list(number = id, body = args$body, state = "closed"))
      if (id == 1) stop("Lost response")
      list(number = id)
    }, .package = "ghclass"
  )
  expect_error(run(preview = FALSE), class = "ghclasspeer_notify_error")
  delivered = run(preview = FALSE)
  expect_equal(delivered$issue, c(1, 2, NA))
  expect_equal(run(preview = FALSE), delivered)
  expect_error(run(preview = FALSE, rubric = c(1, 5)), "differs")
  expect_identical(posts, c("hw-review-ben", "hw-review-amy"))
})

test_that("single-blind delivery reads the chosen branch and accepts only known categories", {
  template = withr::local_tempfile(fileext = ".Rmd")
  writeLines(peer_form_create_rating("accuracy", write_rmd = FALSE), template)
  roster = data.frame(user = c("amy", "ben", "cam"), user_random = paste0("aut", 1:3),
                      rev1 = c("aut2", "aut1", "aut2"))
  paths = character()
  local_mocked_bindings(
    repo_get_file = function(repo, path, branch, ...) {
      expect_identical(branch, "grading")
      paths <<- c(paths, paste0(repo, "/", path))
      "---\nparams:\n  accuracy: 3\n---"
    }, .package = "ghclass"
  )
  run = function() peer_return_rating("org", roster, "rate.Rmd", template,
                                       double_blind = FALSE, branch = "grading", suffix = "-hw")
  plan = run()
  expect_identical(paths, c("org/amy-hw/ben/rate.Rmd", "org/ben-hw/amy/rate.Rmd", "org/cam-hw/ben/rate.Rmd"))
  expect_identical(plan$repo, c("org/ben-hw-review", "org/amy-hw-review"))
  expect_match(plan$body[1], "accuracy 3.00", fixed = TRUE)
  expect_true(is.na(plan$body[2]))
  writeLines("---\nparams:\n  private_grade: 3\n---", template)
  expect_error(run(), "Only helpfulness")
})
