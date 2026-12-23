course_roster = data.frame(user = c("alice", "bob"), user_random = c("aut1", "aut2"),
                           rev1 = c("aut2", "aut1"))

test_that("setup creates private review repos and grants only the assigned user push access", {
  created = permissions = labels = character()
  local_mocked_bindings(
    ghclass_api_v3_req = function(endpoint, owner, repo = NULL, ...) {
      args = list(...)
      if (endpoint == "GET /repos/:owner/:repo") stop("simulated absent repository")
      if (endpoint == "POST /orgs/:owner/repos") {
        created <<- c(created, paste(owner, args$name, args$private))
      } else if (endsWith(endpoint, "/collaborators/:username")) {
        permissions <<- c(permissions, paste(owner, repo, args$username, args$permission))
      } else if (endsWith(endpoint, "/labels")) {
        labels <<- c(labels, paste(owner, repo, args$name))
      } else {
        stop("Unexpected request")
      }
      list(id = 1)
    }, .package = "ghclass"
  )
  result = suppressMessages(peer_init("course", course_roster, prefix = "hw-",
                                      show_label_result = TRUE))
  expect_equal(sort(created), c("course hw-review-alice TRUE", "course hw-review-bob TRUE"))
  expect_equal(sort(permissions), c("course hw-review-alice alice push", "course hw-review-bob bob push"))
  repos = c("hw-alice", "hw-bob", "hw-review-alice", "hw-review-bob")
  expect_equal(sort(labels), sort(c(paste("course", repos, ":pencil: Complete review"),
                                    paste("course", repos, ":mag: Inspect review"))))
  expect_equal(nrow(result), 8)
  expect_true(all(result$created))
})

test_that("supplemental files and issue links follow branch and anonymity settings", {
  withr::local_dir(withr::local_tempdir())
  dir.create("forms")
  writeLines(peer_form_create_review(1, write_rmd = FALSE), "forms/review.Rmd")
  writeLines(peer_form_create_rating(write_rmd = FALSE), "forms/rate.Rmd")
  writeBin(as.raw(c(0, 1, 255)), "forms/guide.bin")
  files = list("alice-hw" = list("task.R" = charToRaw("one")),
               "bob-hw" = list("task.R" = charToRaw("two")),
               "alice-hw-review" = list(), "bob-hw-review" = list())
  issues = list()
  branches = list()
  local_mocked_bindings(
    ghclass_api_v3_req = function(endpoint, repo, ...) {
      args = list(...)
      if (endsWith(endpoint, "/issues")) {
        issues[[repo]] <<- args
        return(list(number = 1))
      }
      if (startsWith(endpoint, "GET") && is.null(args$path)) {
        branches <<- c(branches, list(args$sha))
        return(list(tree = lapply(names(files[[repo]]), function(path) {
          list(path = path, type = "blob", sha = base64enc::base64encode(files[[repo]][[path]]))
        })))
      }
      if (startsWith(endpoint, "GET")) {
        branches <<- c(branches, list(args$ref))
        return(list(content = base64enc::base64encode(files[[repo]][[args$path]])))
      }
      branches <<- c(branches, list(args$branch))
      files[[repo]][[args$path]] <<- base64enc::base64decode(args$content)
      list(content = list(sha = args$content), commit = list(sha = "sent"))
    }, .package = "ghclass"
  )

  suppressMessages({
    peer_assign("course", course_roster, "task.R", "forms/review.Rmd",
                suffix = "-hw", branch = "grading")
    peer_file_add_rev("course", course_roster, "forms/guide.bin",
                      suffix = "-hw", branch = "grading")
  })
  review = issues[["bob-hw-review"]]
  expect_identical(as.character(review$assignees), "bob")
  expect_identical(as.character(review$labels), ":pencil: Complete review")
  expect_match(review$body, "https://github.com/course/bob-hw-review/tree/grading/aut1", fixed = TRUE)
  expect_match(review$body, "/blob/grading/aut1/review.Rmd", fixed = TRUE)
  expect_false(grepl("alice", review$body))
  expect_identical(files[["bob-hw-review"]][["aut1/guide.bin"]], as.raw(c(0, 1, 255)))
  expect_identical(files[["alice-hw-review"]][["aut2/task.R"]], charToRaw("two"))

  scores = peer_score_review("course", course_roster, "review.Rmd", suffix = "-hw",
                             write_csv = FALSE, branch = "grading")
  expect_true(all(is.na(scores$rev1_q1)))
  files[["bob-hw-review"]][["aut1/review.Rmd"]] = charToRaw("feedback")
  for (blind in c(TRUE, FALSE)) {
    folder = if (blind) "rev1" else "bob"
    suppressMessages({
      peer_return("course", course_roster, "task.R", "review.Rmd", "forms/rate.Rmd",
                  double_blind = blind, suffix = "-hw", branch = "grading")
      peer_file_add_aut("course", course_roster, "forms/guide.bin",
                        double_blind = blind, suffix = "-hw", branch = "grading")
    })
    ratings = peer_score_rating("course", course_roster, "rate.Rmd", double_blind = blind,
                                suffix = "-hw", write_csv = FALSE, branch = "grading")
    expect_true(all(is.na(ratings$rev1_c1)))
    author = issues[["alice-hw"]]
    expect_identical(as.character(author$assignees), "alice")
    expect_identical(as.character(author$labels), ":mag: Inspect review")
    expect_identical(grepl("bob", author$body), !blind)
    for (name in c("task.R", "review.Rmd", "rate.Rmd")) {
      expect_match(author$body, paste0("/blob/grading/", folder, "/", name), fixed = TRUE)
    }
    expect_identical(files[["alice-hw"]][[paste0(folder, "/review.Rmd")]], charToRaw("feedback"))
    expect_identical(files[["alice-hw"]][[paste0(folder, "/guide.bin")]], as.raw(c(0, 1, 255)))
  }
  expect_identical(unique(branches), list("grading"))
})

test_that("a quiet supplemental upload still reports failure", {
  file = withr::local_tempfile()
  writeLines("guide", file)
  local_mocked_bindings(
    repo_files = function(...) tibble::tibble(),
    ghclass_api_v3_req = function(...) stop("simulated failure"),
    .package = "ghclass"
  )
  expect_error(peer_file_add_rev("course", course_roster, file, verbose = FALSE), "Failed to upload")
})
