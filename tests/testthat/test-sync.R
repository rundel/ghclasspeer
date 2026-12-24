sync_pair = data.frame(user = c("alice", "bob"), user_random = c("aut1", "aut2"),
                       rev1 = c("aut2", "aut1"))

test_that("synchronization checks every existing destination before transfers", {
  root = withr::local_tempdir()
  dir.create(file.path(root, "bob-review"))
  local_mocked_bindings(
    local_repo_clone = function(...) stop("unexpected clone"),
    .package = "ghclass"
  )
  expect_error(peer_sync("org", sync_pair, root), "repository rooted")
  expect_false(dir.exists(file.path(root, "alice")))
})

test_that("checkout rejects unsafe roots, branches, origins and working trees", {
  dir = withr::local_tempdir()
  dir.create(file.path(dir, ".git"))
  withr::local_envvar(GITHUB_API_URL = "https://api.github.com")
  actual = dir
  upstream = "origin/main"
  url = "https://github.com/org/alice.git"
  config = character()
  dirty = FALSE
  local_mocked_bindings(
    git_find = function(path) actual,
    git_info = function(repo) list(shorthand = "main", head = "refs/heads/main", upstream = upstream),
    git_remote_list = function(repo) data.frame(name = "origin", url = url, stringsAsFactors = FALSE),
    git_config = function(repo) data.frame(name = config),
    git_status = function(repo) data.frame(file = if (dirty) "todo" else character()),
    git_commit_id = function(repo) "initial",
    .package = "gert"
  )
  check = function(branch = NULL) peer_checkout(dir, "org/alice", branch)
  expect_identical(check(), list(branch = "main", revision = "initial"))
  expect_error(check("grading"), "branch")
  upstream = "origin/dev"
  expect_error(check(), "upstream")
  upstream = "origin/main"
  url = "https://github.com/other/alice.git"
  expect_error(check(), "origin")
  url = "git@github.com:org/alice.git"
  config = "remote.origin.pushurl"
  expect_error(check(), "URL override")
  config = character()
  dirty = TRUE
  expect_error(check(), "Uncommitted")
  dirty = FALSE
  actual = dirname(dir)
  expect_error(check(), "repository rooted")
})

test_that("sync clones missing repositories, updates only fast-forwards and records revisions", {
  root = withr::local_tempdir()
  dir.create(file.path(root, "hw-alice"))
  dir.create(file.path(root, "hw-bob"))
  cloned = fetched = character()
  alice = "initial"
  local_mocked_bindings(
    local_repo_clone = function(repo, local_path, branch) {
      expect_identical(branch, "grading")
      cloned <<- c(cloned, repo)
      dir = file.path(local_path, basename(repo))
      dir.create(dir)
      dir
    },
    .package = "ghclass"
  )
  local_mocked_bindings(
    peer_checkout = function(dir, repo, branch) {
      list(branch = branch, revision = if (repo == "org/hw-alice") alice else "current")
    }
  )
  local_mocked_bindings(
    git_remote_ls = function(remote, repo, verbose) {
      data.frame(ref = c("HEAD", "refs/heads/grading"), oid = c("other", "current"),
                 stringsAsFactors = FALSE)
    },
    git_fetch = function(remote, repo, verbose, refspec) {
      fetched <<- c(fetched, basename(repo))
      expect_identical(refspec, "refs/heads/grading:refs/remotes/origin/grading")
    },
    git_commit_id = function(ref, repo) "current",
    git_merge_analysis = function(ref, repo) "fastforward",
    git_branch_fast_forward = function(ref, repo) alice <<- ref,
    .package = "gert"
  )
  result = peer_sync("org", sync_pair, root, prefix = "hw-", branch = "grading")
  expect_setequal(cloned, c("org/hw-review-alice", "org/hw-review-bob"))
  expect_equal(fetched, "hw-alice")
  expect_identical(result$action, c("updated", "unchanged", "cloned", "cloned"))
  expect_true(all(result$revision == "current"))
  expect_true(all(result$branch == "grading"))
  expect_true(all(dir.exists(result$dir)))
  expect_true(all(peer_sync("org", sync_pair, root, "hw-", branch = "grading")$action == "unchanged"))
})

test_that("sync refuses missing, changed and diverged upstream revisions", {
  dir = withr::local_tempdir()
  state = list(branch = "main", revision = "local")
  tip = "remote"
  analysis = "normal"
  local_mocked_bindings(peer_checkout = function(...) state)
  local_mocked_bindings(
    git_remote_ls = function(...) data.frame(ref = "refs/heads/main", oid = tip, stringsAsFactors = FALSE),
    git_fetch = function(...) NULL,
    git_commit_id = function(...) "remote",
    git_merge_analysis = function(...) analysis,
    git_branch_fast_forward = function(...) stop("unexpected update"),
    .package = "gert"
  )
  expect_error(peer_tip(dir, "other"), "Cannot verify")
  expect_error(peer_update(dir, "org/alice", state), "Cannot fast-forward")
  analysis = "up_to_date"
  expect_error(peer_update(dir, "org/alice", state), "Cannot fast-forward")
  tip = "moved"
  expect_error(peer_update(dir, "org/alice", state), "changed during")
})
