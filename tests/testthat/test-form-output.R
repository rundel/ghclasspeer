test_that("both form generators preserve directory names and protect existing files", {
  withr::local_dir(withr::local_tempdir())
  dir.create("my forms")
  for (create in list(function(...) peer_form_create_review(2, ...), peer_form_create_rating)) {
    path = "my forms/blank_form.Rmd"
    suppressMessages(create(fname = "my forms/blank form.rMD"))
    expect_identical(readr::read_file(path), create(write_rmd = FALSE))
    writeLines("previous content", path)
    suppressMessages(create(fname = "blank form", dir = "my forms"))
    expect_identical(readLines(path), "previous content")
    suppressMessages(create(fname = "blank form.RMD", dir = "my forms", overwrite = TRUE))
    expect_identical(readr::read_file(path), create(write_rmd = FALSE))
    expect_error(create(fname = "missing/form"), "does not exist")
    expect_error(create(fname = "nested/name", dir = "my forms"), "plain file name")
    expect_error(create(fname = ""), "nonempty")
    expect_identical(create(dir = "missing", write_rmd = FALSE), create(write_rmd = FALSE))
    unlink(path)
  }
})
