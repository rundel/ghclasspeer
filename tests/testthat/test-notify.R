notify_sample = function(step = "assign", marker = "cycle-1") {
  files = tibble::tibble(
    path = c("slot/work.R", "slot/review.Rmd"),
    target_folder = "slot", category = c("assignment", "review"),
    commit_sha = c("abcdef", NA_character_), previous_edit = FALSE
  )
  peer_notify("course/hw-bob", "spring", step, "bob", files, marker)
}

test_that("a lost issue response is recovered across title and state changes", {
  issues = list()
  requests = character()
  local_mocked_bindings(
    ghclass_api_v3_req = function(endpoint, owner, repo, ...) {
      requests <<- c(requests, endpoint)
      args = list(...)
      if (startsWith(endpoint, "GET")) {
        expect_identical(args$state, "all")
        expect_identical(args$limit, Inf)
        return(issues)
      }
      expect_identical(owner, "course")
      expect_identical(repo, "hw-bob")
      expect_equal(args$assignees, I("bob"))
      expect_equal(args$labels, I(":pencil: Complete review"))
      expect_match(args$body, "/blob/spring/slot/review.Rmd")
      expect_match(args$body, "<!-- ghclasspeer:assign:cycle-1 -->", fixed = TRUE)
      issues <<- list(list(number = 9L, title = "Done", state = "closed", body = args$body))
      stop("Connection lost")
    }, .package = "ghclass"
  )
  expect_error(notify_sample(), class = "ghclasspeer_notify_error")
  expect_identical(notify_sample(), 9L)
  expect_equal(sum(startsWith(requests, "POST")), 1L)
})

test_that("returns link the edit commit and ignore pull requests and earlier publications", {
  local_mocked_bindings(
    ghclass_api_v3_req = function(endpoint, ...) {
      args = list(...)
      if (startsWith(endpoint, "GET")) {
        return(list(list(number = 1L, body = "<!-- ghclasspeer:assign:cycle-1 -->"),
                    list(number = 2L, body = "<!-- ghclasspeer:return:cycle-1 -->", pull_request = list())))
      }
      expect_match(args$body, "/commit/abcdef")
      expect_match(args$body, "<!-- ghclasspeer:return:cycle-1 -->", fixed = TRUE)
      expect_equal(args$labels, I(":mag: Inspect review"))
      list(number = 3L)
    }, .package = "ghclass"
  )
  expect_identical(notify_sample("return"), 3L)
})

test_that("a failed or ambiguous lookup never attempts to post", {
  attempts = 0L
  local_mocked_bindings(
    ghclass_api_v3_req = function(endpoint, ...) {
      if (startsWith(endpoint, "POST")) attempts <<- attempts + 1L
      response()
    }, .package = "ghclass"
  )
  response = function() stop("Read failed")
  expect_error(notify_sample(), class = "ghclasspeer_notify_error")
  response = function() NULL
  expect_error(notify_sample(), class = "ghclasspeer_notify_error")
  response = function() list(list(number = 2L))
  expect_error(notify_sample(), class = "ghclasspeer_notify_error")
  response = function() list(list(number = 1L, body = "<!-- ghclasspeer:assign:cycle-1 -->"),
                             list(number = 2L, body = "<!-- ghclasspeer:assign:cycle-1 -->"))
  expect_error(notify_sample(), "Multiple issues")
  expect_identical(attempts, 0L)
})

test_that("rate limits and ambiguous POST results stop publication without another POST", {
  posts = 0L
  local_mocked_bindings(
    ghclass_api_v3_req = function(endpoint, ...) {
      if (startsWith(endpoint, "GET")) return(list())
      posts <<- posts + 1L
      result()
    }, .package = "ghclass"
  )
  result = function() cli::cli_abort("Try again later", class = "http_error_429")
  expect_error(notify_sample(), class = "ghclass_rate_limit_error")
  result = function() cli::cli_abort("Forbidden", class = "http_error_403",
                                    response_headers = c("x-ratelimit-remaining" = "0"))
  expect_error(notify_sample(), class = "ghclass_rate_limit_error")
  result = function() stop("GitHub secondary rate limit")
  expect_error(notify_sample(), class = "ghclass_rate_limit_error")
  result = function() cli::cli_abort("Forbidden", class = "http_error_403",
                                    response_headers = c("Retry-After" = "5"))
  expect_error(notify_sample(), class = "ghclass_rate_limit_error")
  result = function() list(number = 0L)
  expect_error(notify_sample(), class = "ghclasspeer_notify_error")
  expect_identical(posts, 5L)
})
