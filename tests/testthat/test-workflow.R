test_that("rosters are balanced, reproducible and never assign self reviews", {
  for (n in c(2, 3, 12)) {
    make = function() peer_roster_create(n - 1, letters[1:n], seed = 1, write_csv = FALSE)
    r = make()
    expect_identical(r, make())
    expect_true(all(vapply(r[-(1:2)], function(x) setequal(x, r$user_random), logical(1))))
    expect_true(all(apply(r[-1], 1, anyDuplicated) == 0))
  }
  expect_error(peer_roster_create(1, c("A", "a"), 1, FALSE), "unique")
  r$rev1 = r$user_random
  expect_error(peer_roster_process(r), "distinct")
})

pair = data.frame(user = c("001", "bob"), user_random = c("aut1", "aut2"),
                  rev1 = c("aut2", "aut1"))

test_that("local forms score the correct person and CSV preserves IDs", {
  local_mocked_bindings(repo_get_file = function(...) stop("unexpected request"), .package = "ghclass")
  root = withr::local_tempdir()
  withr::local_dir(root)
  readr::write_csv(pair, "students.csv")
  form = peer_form_create_review(2, title = 'A "quote"', write_rmd = FALSE)
  rating = peer_form_create_rating("fairness", write_rmd = FALSE)
  write_form = function(repo, folder, name, text, score) {
    dir = file.path(root, repo, folder)
    dir.create(dir, recursive = TRUE)
    writeLines(sub("[INSERT SCORE]", score, text, fixed = TRUE), file.path(dir, name))
  }
  write_form("hw-review-bob", "aut1", "review.Rmd", form, 5)
  write_form("hw-review-001", "aut2", "review.Rmd", form, 6)
  write_form("hw-001", "rev1", "rate.Rmd", rating, 3)
  write_form("hw-bob", "rev1", "rate.Rmd", rating, 4)
  scores = peer_score_review("org", "students.csv", "review.Rmd", prefix = "hw-", local_root = root)
  expect_identical(scores$user, pair$user)
  expect_identical(scores$rev1_q1, c("5", "6"))
  expect_true(all(is.na(scores$rev1_q2)))
  expect_true(file.exists("revscores-hw.csv"))
  ratings = peer_score_rating("org", pair, "rate.Rmd", prefix = "hw-", local_root = root)
  expect_identical(ratings$rev1_c1, c("4", "3"))
  expect_true(file.exists("autscores-hw.csv"))
  write_form("hw-001", "bob", "rate.Rmd", rating, 2)
  expect_warning({partial = peer_score_rating("org", pair, "rate.Rmd", FALSE, "hw-",
                                             write_csv = FALSE, local_root = root)}, "Could not read")
  expect_identical(partial$rev1_c1, c(NA_character_, "2"))
})

test_that("scoring does not evaluate student expressions", {
  header = "---\ntitle: !expr stop('evaluated')\nparams:\n  q1_score: 2\n---"
  expect_equal(suppressWarnings(peer_parse_scores(header)), c(q1_score = "2"))
  expect_error(peer_parse_scores("no header"), "Missing YAML")
})

test_that("assignment lists each repo once, keeps binary files and batches issues", {
  trees = character()
  writes = list()
  issues = list()
  bytes = as.raw(c(1, 0, 3))
  local_mocked_bindings(
    repo_files = function(repo, branch) {
      trees <<- c(trees, repo)
      expect_null(branch)
      tibble::tibble(path = c("a.bin", "dir/private", "readme.md"), type = "blob")
    },
    github_api_repo_get_file = function(repo, path, ...) mock_contents(bytes),
    issue_create = function(...) issues <<- list(...),
    .package = "ghclass"
  )
  local_mocked_bindings(peer_repo_put_file = function(repo, path, content, message, ...) {
    writes[[paste(repo, path)]] <<- content
    expect_equal(message, "send")
    list(result = list(commit = list(sha = "sent")))
  })
  r = peer_roster_create(2, letters[1:3], 1, FALSE)
  peer_assign("org", r, message = "send")
  expect_length(unique(trees), 6)
  expect_length(trees, 6)
  expect_length(writes, 6)
  expect_true(all(vapply(writes, identical, logical(1), bytes)))
  expect_length(issues$body, 3)
  expect_true(all(grepl("Review \\[assignment", issues$body)))
  expect_equal(paste0("org/", unlist(issues$assignees), "-review"), issues$repo)
})

test_that("return uses the new baseline SHA and protects previous feedback", {
  writes = list()
  issues = NULL
  local_mocked_bindings(
    repo_files = function(repo, branch) {
      tibble::tibble(path = c("a.R", "aut1/a.R", "aut2/a.R", "rev1/a.R"), sha = if (endsWith(repo, "-review")) "edit" else "old")
    },
    github_api_repo_get_file = function(repo, path, ...) {
      mock_contents(if (path == "a.R") "before" else "after")
    },
    issue_create = function(...) issues <<- list(...),
    .package = "ghclass"
  )
  local_mocked_bindings(peer_repo_put_file = function(repo, path, content, message, branch, sha) {
    writes[[length(writes) + 1]] <<- c(rawToChar(content), sha)
    list(result = list(content = list(sha = "new"), commit = list(sha = "change")))
  })
  suppressWarnings(peer_return("org", pair, "a.R"))
  expect_length(writes, 0)
  expect_null(issues)
  peer_return("org", pair, "a.R", overwrite = TRUE)
  expect_identical(writes, rep(list(c("before", "old"), c("after", "new")), 2))
  expect_true(all(grepl("/commit/change", issues$body)))
})

test_that("a simulated cycle routes forms, unchanged files and scores through ghclass", {
  files = list("hw-001" = list("work.R" = "x"), "hw-bob" = list("work.R" = "y"),
               "hw-review-001" = list("README.md" = ""), "hw-review-bob" = list("README.md" = ""))
  reads = character()
  issues = list()
  local_mocked_bindings(
    ghclass_api_v3_req = function(endpoint, owner, repo, path = NULL, content = NULL, ...) {
      if (startsWith(endpoint, "GET") && is.null(path)) {
        return(list(tree = lapply(names(files[[repo]]), function(p) {
          list(path = p, type = "blob", sha = files[[repo]][[p]])
        })))
      }
      if (startsWith(endpoint, "GET")) {
        reads <<- c(reads, paste(repo, path))
        return(mock_contents(files[[repo]][[path]]))
      }
      if (startsWith(endpoint, "PUT")) {
        value = rawToChar(base64enc::base64decode(content))
        files[[repo]][[path]] <<- value
        return(list(content = list(sha = value), commit = list(sha = "sent")))
      }
      issues[[repo]] <<- list(...)
      list(number = 1)
    }, .package = "ghclass"
  )
  withr::local_dir(withr::local_tempdir())
  suppressMessages({
    peer_form_create_review(1, fname = "review")
    peer_form_create_rating("accuracy", fname = "rate")
    peer_assign("org", pair, local_path_review = "review.Rmd", prefix = "hw-")
  })
  expect_equal(files[["hw-review-bob"]][["aut1/work.R"]], "x")
  expect_match(issues[["hw-review-bob"]]$body, "aut1/review.Rmd")
  files[["hw-review-bob"]][["aut1/review.Rmd"]] =
    sub("[INSERT SCORE]", "8", files[["hw-review-bob"]][["aut1/review.Rmd"]], fixed = TRUE)
  scores = peer_score_review("org", pair, "review.Rmd", "hw-", write_csv = FALSE)
  expect_identical(scores$rev1_q1, c("8", NA_character_))
  suppressMessages(peer_return("org", pair, "work.R", "review.Rmd", "rate.Rmd", prefix = "hw-"))
  expect_false(any(grepl("aut[12]/work.R", reads)))
  expect_match(issues[["hw-001"]]$body, "No direct edits")
  expect_match(issues[["hw-001"]]$body, "rev1/rate.Rmd")
  expect_match(files[["hw-001"]][["rev1/review.Rmd"]], "q1_score: 8")
})
