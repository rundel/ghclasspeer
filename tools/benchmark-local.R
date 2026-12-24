# Run from the package root with Rscript tools/benchmark-local.R.
pkgload::load_all(".", quiet = TRUE)

benchmark_local = function(n) {
  withr::local_dir(withr::local_tempdir())
  roster = peer_roster_create(2, paste0("user", seq_len(n)), seed = 42, write_csv = FALSE)
  repos = file.path("in", roster$user)
  fs::dir_create(repos)
  for (i in seq_len(n)) {
    writeLines(paste("submission", i), file.path(repos[i], "work.R"))
    writeBin(as.raw(0:255), file.path(repos[i], "data.bin"))
  }
  writeLines(sub("[INSERT SCORE]", "5", peer_form_create_review(1, write_rmd = FALSE),
                 fixed = TRUE), "review.Rmd")
  writeLines(sub("[INSERT SCORE]", "3", peer_form_create_rating("fairness", write_rmd = FALSE),
                 fixed = TRUE), "rating.Rmd")
  requests = 0L
  testthat::local_mocked_bindings(
    ghclass_api_v3_req = function(...) {
      requests <<- requests + 1L
      stop("Unexpected API call")
    }, .package = "ghclass"
  )
  paths = c("work.R", "data.bin")
  for (phase in c("empty", "repeat")) {
    elapsed = system.time({
      a = peer_stage("course", roster, paths, "in", "review", local_path_review = "review.Rmd",
                     preview = FALSE)
      b = peer_stage("course", roster, paths, "review", "return", "return",
                     form_review = "review.Rmd", local_path_rating = "rating.Rmd", preview = FALSE)
      r = peer_score_review("course", roster, "review.Rmd", local_root = "review", write_csv = FALSE)
      s = peer_score_rating("course", roster, "rating.Rmd", local_root = "return", write_csv = FALSE)
    })[["elapsed"]]
    stopifnot(all(r$rev1_q1 == "5"), all(r$rev2_q1 == "5"), all(s$rev1_c1 == "3"),
              all(s$rev2_c1 == "3"), nrow(a) == 6*n, nrow(b) == 8*n, requests == 0,
              all(c(a$status, b$status) == if (phase == "empty") "copied" else "unchanged"),
              identical(a$source_md5, a$destination_md5), identical(b$source_md5, b$destination_md5))
    for (slot in c("rev1", "rev2")) {
      reviewer = roster$user[match(roster[[slot]], roster$user_random)]
      expected = file.path(paste0(reviewer, "-review"), roster$user_random, "work.R")
      stopifnot(all(a$source_md5[match(expected, a$destination)] ==
                      unname(tools::md5sum(file.path(repos, "work.R")))))
      stopifnot(all(b$source_md5[match(file.path(roster$user, slot, "work.R"), b$destination)] ==
                      unname(tools::md5sum(file.path(repos, "work.R")))))
    }
    bytes = sum(file.size(fs::dir_ls(c("review", "return"), recurse = TRUE, type = "file")))
    cat(n, phase, elapsed, "seconds,", bytes, "output bytes,", requests, "requests\n")
  }
}

benchmark_local(100)
benchmark_local(300)
