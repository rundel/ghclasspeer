transfer_roster = data.frame(user = c("amy", "bob"), user_random = c("aut1", "aut2"),
                             rev1 = c("aut2", "aut1"), stringsAsFactors = FALSE)

local_transfer_api = function(submission, env = parent.frame()) {
  server = new.env(parent = emptyenv())
  server$files = list(amy = submission, bob = submission, "amy-review" = list(),
                      "bob-review" = list())
  server$trees = server$reads = server$writes = server$issues = character()
  local_mocked_bindings(
    ghclass_api_v3_req = function(endpoint, repo, path = NULL, ...) {
      args = list(...)
      if (endsWith(endpoint, "/issues")) {
        if (startsWith(endpoint, "GET")) return(list())
        server$issues = c(server$issues, repo)
        return(list(number = 1L))
      }
      if (grepl("/git/trees/", endpoint, fixed = TRUE)) {
        server$trees = c(server$trees, repo)
        return(list(tree = lapply(names(server$files[[repo]]), function(name) {
          bytes = server$files[[repo]][[name]]
          list(path = name, sha = digest::digest(bytes), type = "blob", size = length(bytes))
        })))
      }
      key = paste0(repo, "/", path)
      if (startsWith(endpoint, "GET")) {
        server$reads = c(server$reads, key)
        return(mock_contents(server$files[[repo]][[path]]))
      }
      stopifnot(startsWith(endpoint, "PUT"))
      server$writes = c(server$writes, key)
      bytes = base64enc::base64decode(args$content)
      server$files[[repo]][[path]] = bytes
      list(content = list(sha = digest::digest(bytes)), commit = list(sha = "sent"))
    }, .package = "ghclass", .env = env
  )
  server
}

test_that("assignment, return and resume preserve complete binary and text payloads", {
  bytes = list(trailing = as.raw(c(65, 0, 0)), embedded = as.raw(c(65, 0, 66)),
               zeros = raw(4), empty = raw(0), text = charToRaw("plain text\n"))
  server = local_transfer_api(bytes)
  assign = function(resume) suppressMessages(peer_assign("course", transfer_roster, resume = resume))
  assign(FALSE)
  for (name in names(bytes)) {
    expect_identical(server$files[["bob-review"]][[paste0("aut1/", name)]], bytes[[name]])
  }
  assign(TRUE)
  expect_length(server$writes, 2 * length(bytes))
  server$files[["bob-review"]][["aut1/trailing"]] = charToRaw("A")
  expect_error(assign(TRUE), "Conflicting file")
  server$files[["bob-review"]][["aut1/trailing"]] = bytes$trailing
  # Force a fresh download for every file on return, including the empty one.
  for (name in names(bytes)) server$files$amy[[name]] = charToRaw("later submission")
  deliver = function(resume) suppressMessages(peer_return("course", transfer_roster, names(bytes),
                                                          resume = resume))
  deliver(FALSE)
  for (name in names(bytes)) {
    expect_identical(server$files$bob[[paste0("rev1/", name)]], bytes[[name]])
    expect_identical(server$files$amy[[paste0("rev1/", name)]], bytes[[name]])
  }
  writes = server$writes
  deliver(TRUE)
  expect_identical(server$writes, writes)
})

test_that("the API path preserves nested files at the limit and preflights larger files", {
  path = "data/large.bin"
  bytes = raw(1024^2)
  server = local_transfer_api(list("data/large.bin" = bytes))
  suppressMessages(peer_assign("course", transfer_roster, path))
  expect_identical(server$files[["bob-review"]][["aut1/data/large.bin"]], bytes)
  for (size in c(1024^2 + 1, 101 * 1024^2)) {
    local_mocked_bindings(
      repo_files = function(...) tibble::tibble(path = path, type = "blob", size = size),
      .package = "ghclass"
    )
    expect_error(peer_assign("course", transfer_roster, path), "peer_stage")
  }
  expect_length(server$reads, 2)
  expect_length(server$writes, 2)
  expect_length(server$issues, 2)
})

test_that("bad API responses never produce empty or truncated copies", {
  server = local_transfer_api(list("data/work" = charToRaw("abc")))
  local_mocked_bindings(github_api_repo_get_file = function(...) response, .package = "ghclass")
  for (response in list(
    list(size = 2000000, encoding = "none", content = ""),
    list(size = 3, encoding = "none", content = ""),
    list(size = 3, encoding = "base64"),
    list(size = 3, encoding = "base64", content = ""),
    list(size = 3, encoding = "base64", content = "YQ=="),
    list(size = 3, encoding = "base64", content = "Y!WJj"),
    mock_contents(raw())
  )) {
    expect_error(peer_assign("course", transfer_roster, "data/work"), "data/work.*course/amy")
  }
  expect_length(server$writes, 0)
  expect_length(server$issues, 0)
})

test_that("non-files are rejected and resume also checks decoded byte counts", {
  server = local_transfer_api(list(work = charToRaw("abc")))
  local_mocked_bindings(
    github_api_repo_get_file = function(...) list(size = 3, encoding = "base64", content = ""),
    .package = "ghclass"
  )
  files = tibble::tibble(path = "aut1/work", type = "tree")
  expect_error(peer_download("course/amy", files, "aut1/work", NULL), "regular file")
  files$type = "blob"
  expect_error(peer_upload("course/bob-review", files, "aut1", list(work = raw()),
                           "assignment", NULL, NULL, FALSE, resume = TRUE), "Incomplete")
  expect_length(server$writes, 0)
})

test_that("an empty automatic selection creates no folders, forms or issues", {
  server = local_transfer_api(list("README.md" = charToRaw("excluded")))
  form = withr::local_tempfile(fileext = ".Rmd")
  writeLines("blank", form)
  expect_null(peer_assign("course", transfer_roster, local_path_review = form))
  expect_length(server$trees, 4)
  expect_length(server$reads, 0)
  expect_length(server$writes, 0)
  expect_length(server$issues, 0)
})

test_that("empty explicit paths are rejected before contacting GitHub", {
  server = local_transfer_api(list())
  for (path in list(character(), "", "  ", c("work.R", ""), "folder/")) {
    expect_error(peer_assign("course", transfer_roster, path), "nonempty file paths")
    expect_error(peer_return("course", transfer_roster, path), "nonempty file paths")
  }
  expect_error(peer_return("course", transfer_roster, "work.R", form_review = ""),
               "nonempty file paths")
  expect_length(server$trees, 0)
})

test_that("automatic selection excludes dotfiles even without exclusion patterns", {
  submission = list(".env" = raw(1), ".Renviron" = raw(2), ".gitignore" = raw(3),
                    ".github/workflows/knit.yaml" = raw(4), "work.R" = raw(5),
                    "README.md" = raw(6))
  server = local_transfer_api(submission)
  suppressMessages(peer_assign("course", transfer_roster))
  expect_identical(server$reads, c("amy/work.R", "bob/work.R"))
  suppressMessages(peer_assign("course", transfer_roster, exclude_pattern = NULL,
                               overwrite = TRUE))
  expect_identical(server$reads[3:6], c("amy/work.R", "amy/README.md",
                                         "bob/work.R", "bob/README.md"))
  selected = c(".Renviron", ".github/workflows/knit.yaml")
  expect_warning(suppressMessages(peer_assign("course", transfer_roster, selected,
                                              exclude_pattern = "*")), "hidden paths")
  for (name in selected) {
    expect_identical(server$files[["bob-review"]][[paste0("aut1/", name)]], submission[[name]])
  }
})

test_that("explicit local staging warns on hidden paths and preserves the selection", {
  withr::local_dir(withr::local_tempdir())
  for (user in transfer_roster$user) {
    dir.create(file.path("in", user, "data"), recursive = TRUE)
    writeLines("example", file.path("in", user, "data/.hidden"))
  }
  expect_warning({
    manifest = peer_stage("course", transfer_roster, "data/.hidden", "in", "out")
  }, "hidden paths")
  expect_true(all(endsWith(manifest$destination, "/data/.hidden")))
  expect_true(all(manifest$status == "new"))
})

test_that("transfer reads scale with submissions plus edited copies", {
  roster = data.frame(user = c("amy", "bob", "cy"), user_random = c("aut1", "aut2", "aut3"),
                      rev1 = c("aut2", "aut3", "aut1"), rev2 = c("aut3", "aut1", "aut2"),
                      stringsAsFactors = FALSE)
  submission = list("work.R" = charToRaw("submission"), "data.bin" = as.raw(0:255))
  server = local_transfer_api(submission)
  server$files$cy = submission
  server$files[["cy-review"]] = list()
  originals = as.vector(outer(roster$user, names(submission), paste, sep = "/"))
  suppressMessages(peer_assign("course", roster))
  expect_identical(sort(server$trees), sort(names(server$files)))
  expect_identical(sort(server$reads), sort(originals))
  expect_length(server$writes, 12)
  expect_length(server$issues, 3)

  server$trees = server$reads = server$writes = server$issues = character()
  server$files[["bob-review"]][["aut1/work.R"]] = charToRaw("suggestion")
  suppressMessages(peer_return("course", roster, names(submission)))
  expect_identical(sort(server$trees), sort(names(server$files)))
  expect_identical(sort(server$reads), sort(c(originals, "bob-review/aut1/work.R")))
  expect_length(server$writes, 13)
  expect_length(server$issues, 3)
  expect_identical(server$files$amy[["rev1/work.R"]], charToRaw("suggestion"))
  expect_identical(server$files$amy[["rev2/work.R"]], submission[["work.R"]])
})
