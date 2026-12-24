test_that("setup distinguishes existing labels from validation errors without extra requests", {
  calls = 0L
  local_mocked_bindings(ghclass_api_v3_req = function(endpoint, name, ...) {
    calls <<- calls + 1L
    stopifnot(startsWith(endpoint, "POST"))
    code = if (grepl("pencil", name)) "already_exists" else "invalid"
    e = simpleError("Validation failed")
    e$response_content = list(errors = list(list(field = "name", code = code)))
    class(e) = c("http_error_422", class(e))
    stop(e)
  }, .package = "ghclass")
  expect_warning({
    result = suppressMessages(peer_issue_label_apply("o", "o/repo", show_label_result = TRUE))
  }, "Failed to create 1 label")
  expect_equal(calls, 2L)
  expect_identical(result$status, c("existing", "failed"))
  expect_identical(result$error, c(NA_character_, "Validation failed"))
})

test_that("ambiguous validation errors check just the affected label", {
  calls = character()
  local_mocked_bindings(ghclass_api_v3_req = function(endpoint, name, ...) {
    calls <<- c(calls, substr(endpoint, 1, 3))
    if (startsWith(endpoint, "GET")) return(list(name = name))
    if (grepl("pencil", name)) return(list(id = 1))
    e = simpleError("Validation failed")
    class(e) = c("http_error_422", class(e))
    stop(e)
  }, .package = "ghclass")
  result = suppressMessages(peer_issue_label_apply("o", "o/repo", verbose = TRUE,
                                                  show_label_result = TRUE))
  expect_identical(result$status, c("created", "existing"))
  expect_identical(calls, c("POS", "POS", "GET"))
})

test_that("permission errors warn and rate limiting stops label creation", {
  message = "Access denied"
  local_mocked_bindings(ghclass_api_v3_req = function(...) stop(message), .package = "ghclass")
  setup = function() suppressMessages(peer_issue_label_apply("o", "o/repo"))
  expect_warning(setup(), "Failed to create 2 labels")
  message = "Secondary rate limit"
  expect_error(setup(), class = "ghclass_rate_limit_error")
})
