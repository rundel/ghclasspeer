test_that("peer requests use the gh credential fallback without an environment token", {
  withr::local_envvar(c(GITHUB_PAT = NA, GITHUB_TOKEN = NA, R_ENVIRON_USER = withr::local_tempdir()))
  lookups = 0L
  local_mocked_bindings(
    gh_token = function(...) {
      lookups <<- lookups + 1L
      "mock-credential"
    },
    gh = function(endpoint, .token, ...) {
      expect_true(identical(as.character(.token), "mock-credential"))
      list(id = 1)
    },
    .package = "gh"
  )
  result = github_api_label_create("org/test", "Review", "123456", "Read feedback")
  expect_equal(result$id, 1)
  expect_equal(lookups, 1L)
})
