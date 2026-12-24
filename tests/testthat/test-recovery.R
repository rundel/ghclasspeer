retry_roster = data.frame(user = c("alice", "bob"), user_random = c("aut1", "aut2"),
                          rev1 = c("aut2", "aut1"))

test_that("a retry after failed issues verifies uploads and skips closed notifications", {
  files = list("alice-review" = list(), "bob-review" = list())
  issues = list("alice-review" = list(), "bob-review" = list())
  writes = character()
  posts = character()
  local_mocked_bindings(
    repo_files = function(repo, branch) {
      if (!endsWith(repo, "-review")) return(tibble::tibble(path = "work.R", type = "blob"))
      tibble::tibble(path = names(files[[basename(repo)]]))
    },
    github_api_repo_get_file = function(repo, path, ...) {
      if (path == "work.R") return(mock_contents("source"))
      mock_contents(files[[basename(repo)]][[path]])
    },
    ghclass_api_v3_req = function(endpoint, repo, path = NULL, content = NULL, ...) {
      if (startsWith(endpoint, "PUT")) {
        writes <<- c(writes, repo)
        files[[repo]][[path]] <<- rawToChar(base64enc::base64decode(content))
        return(list(commit = list(sha = "uploaded")))
      }
      args = list(...)
      if (startsWith(endpoint, "GET")) {
        expect_identical(args$state, "all")
        return(issues[[repo]])
      }
      posts <<- c(posts, repo)
      if (length(posts) == 2) stop("interrupted issue")
      issues[[repo]] <<- list(list(title = args$title, body = args$body, state = "closed"))
      list(number = 1)
    },
    .package = "ghclass"
  )
  assign_files = function(resume) suppressMessages(peer_assign("org", retry_roster, resume = resume))
  expect_error(assign_files(FALSE), "alice-review")
  expect_identical(posts, c("bob-review", "alice-review"))
  files[["bob-review"]][["aut1/work.R"]] = "student changes"
  expect_identical(assign_files(TRUE), "org/alice-review")
  expect_null(assign_files(TRUE))
  expect_identical(posts, c("bob-review", "alice-review", "alice-review"))
  expect_identical(writes, c("bob-review", "alice-review"))
  expect_identical(files[["bob-review"]][["aut1/work.R"]], "student changes")
  expect_match(issues[["alice-review"]][[1]]$body, "aut2")
})

test_that("a return stopped after the baseline can safely finish its edit", {
  writes = character()
  dest = list()
  issues = list()
  local_mocked_bindings(
    repo_files = function(repo, branch) {
      if (endsWith(repo, "-review")) {
        return(tibble::tibble(path = c("aut1/work.R", "aut2/work.R"), sha = "edited"))
      }
      tibble::tibble(path = c("work.R", names(dest[[repo]])), sha = "base")
    },
    github_api_repo_get_file = function(repo, path, ...) {
      if (endsWith(repo, "-review")) return(mock_contents("edited"))
      if (path == "work.R") return(mock_contents("base"))
      mock_contents(dest[[repo]][[path]])
    },
    ghclass_api_v3_req = function(...) list(),
    issue_create = function(repo, body, ...) {
      issues <<- as.list(body)
      lapply(repo, function(x) list(result = list(number = 1)))
    },
    .package = "ghclass"
  )
  local_mocked_bindings(peer_repo_put_file = function(repo, path, content, message, branch, sha) {
    content = rawToChar(content)
    writes <<- c(writes, content)
    if (length(writes) == 2) return(list(error = simpleError("interrupted upload")))
    if (content == "edited") expect_identical(sha, "base")
    dest[[repo]][[path]] <<- content
    list(result = list(content = list(sha = content), commit = list(sha = "edit-commit")))
  })
  retry = function(resume) peer_return("org", retry_roster, "work.R", resume = resume)
  expect_error(retry(FALSE), "interrupted upload")
  expect_length(issues, 0)
  expect_identical(dest[["org/alice"]][["rev1/work.R"]], "base")
  retry(TRUE)
  expect_identical(writes, c("base", "edited", "edited", "base", "edited"))
  expect_true(all(grepl("/commit/edit-commit", unlist(issues))))
  retry(TRUE)
  expect_length(writes, 5)
  expect_true(all(grepl("Review changes suggested.*blob/HEAD/rev1/work.R", unlist(issues))))
})

test_that("resume fails safely on ambiguous issues or conflicting files", {
  local_mocked_bindings(
    ghclass_api_v3_req = function(...) list(list(title = "Assigning review", body = "Unrelated")),
    github_api_repo_get_file = function(...) mock_contents("student work"),
    .package = "ghclass"
  )
  local_mocked_bindings(peer_repo_put_file = function(...) stop("unexpected write"))
  expect_error(peer_assign("org", retry_roster, overwrite = TRUE, resume = TRUE), "Cannot combine")
  expect_error(peer_assign("org", retry_roster, resume = TRUE), "Inspect the existing")
  expect_error(peer_download("org/alice", tibble::tibble(), "work.R", NULL, strict = TRUE),
               "Missing")
  expect_error(peer_upload("org/alice", tibble::tibble(path = "rev1/work.R", sha = "old"),
                           "rev1", list("work.R" = "edited"), "assignment", NULL, NULL,
                           FALSE, list("work.R" = "base"), TRUE), "Conflicting file")
})
