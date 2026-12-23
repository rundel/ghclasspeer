stage_pair = data.frame(user = c("amy", "bob"), user_random = c("aut1", "aut2"),
                        rev1 = c("aut2", "aut1"))

test_that("local assignment and return agree with simulated uploads byte for byte", {
  withr::local_dir(withr::local_tempdir())
  for (user in stage_pair$user) {
    dir.create(file.path("in", user, "data"), recursive = TRUE)
    writeBin(c(as.raw(0), charToRaw(user)), file.path("in", user, "data/x.bin"))
  }
  writeLines(peer_form_create_review(1, write_rmd = FALSE), "review.Rmd")
  writeLines(peer_form_create_rating(write_rmd = FALSE), "rating.Rmd")
  plan = function(preview) {
    peer_stage("org", stage_pair, "data/x.bin", "in", "out",
               local_path_review = "review.Rmd", preview = preview)
  }
  expect_true(all(plan(TRUE)$status == "new"))
  expect_false(dir.exists("out"))
  assigned = plan(FALSE)
  expect_true(all(assigned$status == "copied"))
  expect_true(all(plan(FALSE)$status == "unchanged"))
  expect_identical(assigned$source_md5, assigned$destination_md5)
  remote = list()
  local_mocked_bindings(
    repo_files = function(repo, ...) {
      if (!endsWith(repo, "-review")) return(tibble::tibble(path = "data/x.bin", sha = "base"))
      if (!length(remote)) return(tibble::tibble())
      tibble::tibble(path = c("aut1/data/x.bin", "aut2/data/x.bin", "aut1/review.Rmd",
                              "aut2/review.Rmd"), sha = "other")
    },
    github_api_repo_get_file = function(repo, path, ...) {
      if (endsWith(repo, "-review")) return(mock_contents(remote[[file.path(basename(repo), path)]]))
      mock_contents(ghclass::read_bin_file(file.path("in", basename(repo), path)))
    },
    issue_create = function(...) list(),
    .package = "ghclass"
  )
  local_mocked_bindings(peer_repo_put_file = function(repo, path, content, ...) {
    remote[[file.path(basename(repo), path)]] <<- content
    list(result = list(content = list(sha = "base"), commit = list(sha = "sent")))
  })
  peer_assign("org", stage_pair, "data/x.bin", local_path_review = "review.Rmd")
  compare = function(plan, dir) {
    for (name in plan$destination) {
      expect_identical(ghclass::read_bin_file(file.path(dir, name)), remote[[name]])
    }
  }
  compare(assigned, "out")
  edit = "bob-review/aut1/data/x.bin"
  remote[[edit]] = as.raw(1:10)
  writeBin(remote[[edit]], file.path("out", edit))
  expect_equal(plan(TRUE)$status[assigned$destination == edit], "conflict")
  expect_error(plan(FALSE), "conflicts")
  peer_return("org", stage_pair, "data/x.bin", "review.Rmd", "rating.Rmd")
  returned = peer_stage("org", stage_pair, "data/x.bin", "out", "returned", "return",
                        form_review = "review.Rmd", local_path_rating = "rating.Rmd", preview = FALSE)
  compare(returned, "returned")
  expect_true("amy/rev1/data/x.bin" %in% returned$destination)
  named = peer_stage("org", stage_pair, "data/x.bin", "out", "named", "return", double_blind = FALSE)
  expect_true("amy/bob/data/x.bin" %in% named$destination)
})

test_that("staging refuses invalid paths and preflights every transfer", {
  withr::local_dir(withr::local_tempdir())
  dir.create("in/amy", recursive = TRUE)
  writeLines("test", "in/amy/a")
  stage = function(path, output = "out", preview = TRUE) {
    peer_stage("org", stage_pair, path, "in", output, preview = preview)
  }
  expect_equal(stage("a")$status, c("new", "missing"))
  expect_error(stage("a", preview = FALSE), "Missing")
  expect_false(dir.exists("out"))
  for (path in c("../a", "a/.git/config", "/a", "C:/a", "dir\\a", ".", "")) {
    expect_error(stage(path), "safe relative")
  }
  expect_error(stage(c("a", "A")), "Duplicate")
  expect_error(stage("a", "in/out"), "separate")
  if (.Platform$OS.type != "windows") {
    file.symlink("amy", "in/bob")
    expect_error(stage("a"), "symbolic links")
  }
})
