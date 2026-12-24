privacy_roster = data.frame(user = c("amy", "ben"), user_random = c("aut1", "aut2"),
                            rev1 = c("aut2", "aut1"))
privacy_source = paste0("\ufeff---\r\ntitle: !expr stop('never evaluate')\r\n",
                        "author:\r\n- name: Example Name\r\n  email: private@example.org\r\n",
                        "output: html_document\r\n---\r\n\r\nauthor: body text\r\n")
privacy_copy = sub("author:\r\n- name: Example Name\r\n  email: private@example.org\r\n",
                   "", privacy_source, fixed = TRUE)

test_that("submission scanning removes structured author metadata only", {
  redact = function(text) peer_submission(list(work.Rmd = text), "org/amy", TRUE)[[1]]
  expect_identical(suppressMessages(redact(privacy_source)), charToRaw(privacy_copy))
  expect_identical(suppressMessages(redact(charToRaw(privacy_source))), charToRaw(privacy_copy))
  for (field in c("author: Example Name", "author: |\n  Example\n  Name",
                  "'author': [Example, Name]", "authors:\n  - name: Example Name")) {
    text = paste0("---\n", field, "\ntitle: Test\n...\nBody")
    expect_identical(suppressMessages(redact(text)), charToRaw("---\ntitle: Test\n...\nBody"))
  }
  expect_identical(redact("author: body only"), "author: body only")
  expect_error(redact("---\nauthor: [oops\n---\n"), "malformed")
  expect_error(redact("---\nauthor: Example Name\n"), "malformed")
  expect_error(redact("---\n{author: Name, title: Title}\n---\n"), "unsupported")
  expect_warning({
    retained = peer_submission(list(work.Rmd = privacy_source), "org/amy", FALSE)
  }, "Keeping identifying")
  expect_identical(retained$work.Rmd, privacy_source)
})

test_that("staging previews removal, preserves originals and compares distributed bytes", {
  withr::local_dir(withr::local_tempdir())
  fs::dir_create(c("in/amy", "in/ben"))
  for (name in privacy_roster$user) writeBin(charToRaw(privacy_source), file.path("in", name, "work.Rmd"))
  stage = function(preview) peer_stage("org", privacy_roster, "work.Rmd", "in", "out", preview = preview)
  expect_message({plan = stage(TRUE)}, "Removing YAML")
  expect_true(all(plan$redacted))
  expect_false(dir.exists("out"))
  sent = suppressMessages(stage(FALSE))
  expect_true(all(sent$input_md5 != sent$source_md5))
  expect_identical(sent$source_md5, sent$destination_md5)
  expect_identical(ghclass::read_bin_file("in/amy/work.Rmd"), charToRaw(privacy_source))
  expect_identical(ghclass::read_bin_file("out/ben-review/aut1/work.Rmd"), charToRaw(privacy_copy))
  expect_true(all(suppressMessages(stage(FALSE))$status == "unchanged"))
  returned = peer_stage("org", privacy_roster, "work.Rmd", "out", "returned", "return",
                        preview = FALSE)
  expect_identical(returned$source_md5, sent$destination_md5)
})

test_that("API assignment and return use the same redacted baseline", {
  uploads = list()
  local_mocked_bindings(
    ghclass_api_v3_req = function(endpoint, repo, path = NULL, content = NULL, ...) {
      if (endsWith(endpoint, "/issues")) return(list(number = 1L))
      reviewer = endsWith(repo, "-review")
      if (is.null(path)) {
        if (reviewer && !length(uploads)) return(list(tree = list()))
        paths = if (reviewer) c("aut1/work.Rmd", "aut2/work.Rmd") else "work.Rmd"
        return(list(tree = lapply(paths, function(p) {
          list(path = p, type = "blob", sha = if (reviewer) "copy" else "original")
        })))
      }
      if (startsWith(endpoint, "GET")) {
        bytes = charToRaw(if (reviewer) privacy_copy else privacy_source)
        return(list(encoding = "base64", size = length(bytes), content = base64enc::base64encode(bytes)))
      }
      uploads[[length(uploads) + 1L]] <<- base64enc::base64decode(content)
      list(content = list(sha = "copy"), commit = list(sha = "sent"))
    }, .package = "ghclass"
  )
  suppressMessages({
    peer_assign("org", privacy_roster, "work.Rmd")
    peer_return("org", privacy_roster, "work.Rmd")
  })
  expect_identical(uploads, rep(list(charToRaw(privacy_copy)), 4L))
})
