score_pair = data.frame(user = c("amy", "ben"), user_random = c("aut1", "aut2"),
                        rev1 = c("aut2", "aut1"))

test_that("an instructor template and rubric control column order and validation", {
  withr::local_dir(withr::local_tempdir())
  writeLines(peer_form_create_review(2, write_rmd = FALSE), "blank.Rmd")
  dir.create("ben-review/aut1", recursive = TRUE)
  dir.create("amy-review/aut2", recursive = TRUE)
  writeLines("---\nparams:\n  q2_score: 9.5\n  q1_score: 0\n---", "ben-review/aut1/work.Rmd")
  writeLines("---\nparams:\n  q1_score: 5\n  q2_score: [INSERT SCORE]\n---", "amy-review/aut2/work.Rmd")
  collect = function(template = "blank.Rmd", write_csv = FALSE) {
    peer_score_review("course", score_pair, "work.Rmd", write_csv = write_csv,
                      local_root = ".", template = template,
                      rubric = list(q2_score = c(0, 10), q1_score = c(0, 5)))
  }
  scores = collect()
  expect_identical(scores$rev1_q1, c("0", "5"))
  expect_identical(scores$rev1_q2, c("9.5", NA_character_))
  expect_identical(collect(NULL)$rev1_q1, scores$rev1_q2)

  writeLines("existing", "revscores.csv")
  for (bad in c("-1", "5.5", "text", ".inf", ".nan")) {
    writeLines(paste0("---\nparams:\n  q2_score: 7\n  q1_score: ", bad, "\n---"),
               "ben-review/aut1/work.Rmd")
    expect_error(collect(write_csv = TRUE), "Invalid score for.*q1_score")
    expect_identical(readLines("revscores.csv"), "existing")
  }
  writeLines("---\nparams:\n  q3_score: 1\n  q2_score: 8\n---", "ben-review/aut1/work.Rmd")
  expect_error(collect(), "Inconsistent score fields")
})

test_that("invalid rubric or template is rejected before reading submissions", {
  local_mocked_bindings(repo_get_file = function(...) stop("unexpected request"), .package = "ghclass")
  template = withr::local_tempfile(fileext = ".Rmd")
  writeLines(peer_form_create_rating("accuracy", write_rmd = FALSE), template)
  collect = function(rubric, file = template) {
    peer_score_rating("org", score_pair, "rating.Rmd", template = file, rubric = rubric,
                      write_csv = FALSE)
  }
  expect_error(collect(list(fairness = c(1, 4))), "match the template")
  expect_error(collect(c(4, 1)), "finite lower")
  expect_error(collect(list(accuracy = c(1, Inf))), "finite lower")
  expect_error(collect(list(c(1, 4))), "named pair")
  expect_error(collect(NULL, "absent.Rmd"), "Missing template")
})

test_that("long output retains each author's rating of a repeated reviewer", {
  custom = data.frame(user = c("amy", "ben", "cam"), user_random = paste0("aut", 1:3),
                      rev1 = c("aut2", "aut1", "aut2"))
  withr::local_dir(withr::local_tempdir())
  local_mocked_bindings(
    repo_get_file = function(repo, path, ...) {
      if (repo == "org/ben") return(NULL)
      value = if (repo == "org/amy") 4 else 1
      paste0("---\nparams:\n  fairness: ", value, "\n  accuracy: ' '\n---")
    }, .package = "ghclass"
  )
  expect_error(peer_score_rating("org", custom, "rate.Rmd"), "long")
  expect_warning({
    out = peer_score_rating("org", custom, "rate.Rmd", layout = "long", rubric = c(1, 4))
  }, "Could not read")
  expect_identical(out$user, c("ben", "amy", "ben"))
  expect_identical(out$author_id, custom$user_random)
  expect_identical(out$rev_no, rep("rev1", 3))
  expect_identical(out$c1, c("4", NA_character_, "1"))
  expect_true(all(is.na(out$c2)))
  expect_true(file.exists("autscores.csv"))
  expect_error(peer_score_rating("org", custom, "rate.Rmd", layout = "long",
                                 rubric = c(1, 3)), "Invalid score")
})

test_that("a template does not mask a completely missing collection", {
  withr::local_dir(withr::local_tempdir())
  writeLines(peer_form_create_review(1, write_rmd = FALSE), "blank.Rmd")
  expect_error(suppressWarnings(peer_score_review(
    "org", score_pair, "review.Rmd", local_root = ".", template = "blank.Rmd"
  )), "No readable forms")
  expect_false(file.exists("revscores.csv"))
})

test_that("wide ratings match reviewers independently within each slot", {
  roster = data.frame(user = c("amy", "ben", "cam"), user_random = paste0("aut", 1:3),
                      rev1 = c("aut2", "aut3", "aut1"), rev2 = c("aut3", "aut1", "aut2"))
  local_mocked_bindings(
    repo_get_file = function(repo, path, ...) {
      author = match(basename(repo), roster$user)
      slot = as.numeric(sub("rev", "", dirname(path)))
      paste0("---\nparams:\n  a: ", author, "\n  b: ", slot, "\n---")
    }, .package = "ghclass"
  )
  out = peer_score_rating("org", roster, "rate.Rmd", rubric = c(1, 4), write_csv = FALSE)
  expect_identical(out$rev1_c1, c("3", "1", "2"))
  expect_identical(out$rev2_c1, c("2", "3", "1"))
  expect_identical(out$rev1_c2, rep("1", 3))
  expect_identical(out$rev2_c2, rep("2", 3))
})
