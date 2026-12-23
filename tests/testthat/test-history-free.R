test_that("a nested packet commits only the selected files in the destination", {
  withr::local_dir(withr::local_tempdir())
  roster = peer_roster_create(1, c("amy", "bob"), seed = 12, write_csv = FALSE)
  for (user in roster$user) {
    source = file.path("copies", user)
    dir.create(file.path(source, "project", "data"), recursive = TRUE)
    dir.create(file.path(source, ".git"))
    writeLines("private metadata", file.path(source, ".git", "config"))
    writeLines("notes", file.path(source, "project", "private.txt"))
    writeLines("mean(1:5)", file.path(source, "project", "work.R"))
    writeBin(as.raw(c(1, 0, 0)), file.path(source, "project", "data", "x.bin"))
    dir.create(paste0(source, "-review"))
  }
  selected = c("project/work.R", "project/data/x.bin")
  plan = peer_stage("course", roster, selected, "copies", "packets", preview = FALSE)
  expect_length(list.files("packets", recursive = TRUE, all.files = TRUE), 4)
  expect_error(peer_stage("course", roster, ".git/config", "copies", "packets"), "metadata")

  commits = list()
  heads = list()
  local_mocked_bindings(
    peer_checkout = function(...) list(revision = "initial", branch = "main"),
    peer_tip = function(dir, branch) if (is.null(heads[[dir]])) "initial" else heads[[dir]],
    peer_commit = function(dir, paths, message) {
      commits[[basename(dir)]] <<- paths
      "sent"
    },
    peer_push = function(dir, branch) heads[[dir]] <<- "sent"
  )
  peer_publish(plan, "copies", "sent.rds", notify = FALSE, preview = FALSE)
  expect_setequal(names(commits), paste0(roster$user, "-review"))
  for (repo in names(commits)) {
    expected = plan$destination[startsWith(plan$destination, paste0(repo, "/"))]
    expect_setequal(file.path(repo, commits[[repo]]), expected)
    expect_setequal(list.files(file.path("copies", repo), all.files = TRUE, recursive = TRUE),
                    commits[[repo]])
  }
})
