publish_roster = data.frame(user = c("amy", "bob"), user_random = c("aut1", "aut2"),
                            rev1 = c("aut2", "aut1"), stringsAsFactors = FALSE)

local_publication = function(env = parent.frame()) {
  root = withr::local_tempdir(.local_envir = env)
  withr::local_dir(root, .local_envir = env)
  repos = c("amy", "bob", "amy-review", "bob-review")
  for (repo in repos) dir.create(file.path("copies", repo), recursive = TRUE)
  for (author in publish_roster$user) writeLines(author, file.path("copies", author, "work.R"))

  state = new.env(parent = emptyenv())
  state$manifest = peer_stage("course", publish_roster, "work.R", "copies", "assigned",
                              preview = FALSE)
  state$head = state$remote = stats::setNames(rep("start", length(repos)), repos)
  state$commits = state$notices = list()
  state$pushes = character()
  local_mocked_bindings(
    peer_checkout = function(dir, repo, branch) {
      list(branch = "main", revision = state$head[[basename(dir)]])
    },
    peer_tip = function(dir, branch) state$remote[[basename(dir)]],
    peer_commit = function(dir, paths, message) {
      name = basename(dir)
      id = paste0("revision", length(state$commits) + 1L)
      state$commits[[id]] = list(repo = name, paths = paths,
                                 text = lapply(file.path(dir, paths), readLines))
      state$head[[name]] = id
      id
    },
    peer_push = function(dir, branch) {
      name = basename(dir)
      state$pushes = c(state$pushes, name)
      state$remote[[name]] = state$head[[name]]
      if (isTRUE(state$lost_push)) stop("lost push response")
    },
    peer_notify = function(repo, branch, step, assignee, files, marker) {
      name = basename(repo)
      expect_identical(state$remote[[name]], state$head[[name]])
      i = length(state$notices) + 1L
      state$notices[[i]] = list(repo = repo, step = step, assignee = assignee,
                               files = files, marker = marker)
      if (isTRUE(state$lost_issue)) stop("lost issue response")
      i
    },
    .env = env
  )
  state
}

test_that("a retry after lost push and issue responses reuses the publication", {
  state = local_publication()
  publish = function(...) peer_publish(state$manifest, "copies", "progress.rds", ...)
  expect_true(all(publish()$phase == "new"))
  expect_false(file.exists("progress.rds"))
  expect_false(file.exists("copies/bob-review/aut1/work.R"))
  state$lost_push = TRUE
  expect_error(publish(preview = FALSE), "lost push response")
  expect_equal(readRDS("progress.rds")$progress$phase, c("committed", "new"))
  expect_length(state$notices, 0)
  expect_false(dir.exists("progress.rds.lock"))

  state$lost_push = FALSE
  state$lost_issue = TRUE
  expect_error(publish(preview = FALSE), "lost issue response")
  expect_equal(readRDS("progress.rds")$progress$phase, c("pushed", "new"))
  expect_identical(state$pushes, "bob-review")
  state$lost_issue = FALSE
  done = publish(preview = FALSE)
  expect_identical(state$notices[[1]]$marker, state$notices[[2]]$marker)
  expect_identical(state$notices[[2]]$assignee, "bob")
  expect_true(all(done$phase == "notified"))
  expect_equal(done$issue, c(2, 3))
  expect_identical(publish(preview = FALSE), done)
  expect_identical(state$pushes, c("bob-review", "amy-review"))
  expect_length(state$commits, 2)
  expect_length(state$notices, 3)
})

test_that("return commits the distributed version before edits and links only changes", {
  state = local_publication()
  peer_publish(state$manifest, "copies", "assign.rds", notify = FALSE, preview = FALSE)
  expect_length(state$notices, 0)
  writeLines("later author version", "copies/amy/work.R")
  writeLines("feedback", "copies/bob-review/aut1/work.R")
  returned = peer_stage("course", publish_roster, "work.R", "copies", "returned",
                        step = "return", preview = FALSE)
  publish = function(baseline) peer_publish(returned, "copies", "return.rds",
                                             baseline = baseline, preview = FALSE)
  expect_error(publish(NULL), "manifest")
  result = publish(state$manifest)
  expect_identical(state$commits$revision3$text, list("amy"))
  expect_identical(state$commits$revision4$text, list("feedback"))
  expect_identical(state$commits$revision5$text, list("bob"))
  expect_equal(result$revision, c("revision4", "revision5"))
  expect_identical(state$notices[[1]]$files$commit_sha, "revision4")
  expect_true(is.na(state$notices[[2]]$files$commit_sha))
  expect_identical(readLines("copies/amy/rev1/work.R"), "feedback")
  expect_identical(readLines("copies/amy/work.R"), "later author version")
  expect_identical(readLines("assigned/bob-review/aut1/work.R"), "amy")
})

test_that("changed manifests, staged content and destination conflicts stop publication", {
  state = local_publication()
  run = function(manifest) peer_publish(manifest, "copies", "progress.rds", preview = FALSE)
  bad = state$manifest
  bad$destination[1] = "amy-review/aut2/unexpected"
  expect_error(run(bad), "unmodified")
  dir.create("copies/bob-review/aut1")
  writeLines("existing", "copies/bob-review/aut1/work.R")
  expect_error(run(state$manifest), "Existing destination")
  expect_identical(readLines("copies/bob-review/aut1/work.R"), "existing")
  writeLines("tampered", "assigned/amy-review/aut2/work.R")
  expect_error(run(state$manifest), "Staged files have changed")
  expect_false(file.exists("progress.rds"))
  expect_length(state$commits, 0)
  expect_length(state$pushes, 0)
  expect_length(state$notices, 0)
})

test_that("deferred notifications require the confirmed remote revision", {
  state = local_publication()
  run = function(notify, ...) peer_publish(state$manifest, "copies", "progress.rds",
                                            notify = notify, preview = FALSE, ...)
  expect_true(all(run(FALSE)$phase == "pushed"))
  expect_error(run(TRUE, branch = "different"), "different publication")
  state$remote[["bob-review"]] = "start"
  expect_error(run(TRUE), "revision|verify")
  expect_length(state$notices, 0)
  state$remote = state$head
  expect_true(all(run(TRUE)$phase == "notified"))
  expect_length(state$notices, 2)
  expect_length(state$pushes, 2)
})

test_that("a private ledger limits concurrent writers and preserves issue eligibility", {
  state = local_publication()
  post = function(ledger) peer_publish(state$manifest, "copies", ledger, assigned = "amy",
                                       preview = FALSE)
  expect_error(post("copies/progress.rds"), "ledger")
  expect_error(post("assigned/progress.rds"), "separate")
  dir.create("locked.rds.lock")
  expect_error(post("locked.rds"), "locked")
  expect_true(dir.exists("locked.rds.lock"))
  expect_length(state$commits, 0)
  post("progress.rds")
  expect_identical(state$notices[[1]]$assignee, character())
  expect_identical(state$notices[[2]]$assignee, "amy")
})
