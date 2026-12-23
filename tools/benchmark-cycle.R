# Rscript tools/benchmark-cycle.R
# Synthetic existing repositories, no network, Git subprocesses or issue delays.
# Measure package work and filesystem I/O. Mock requests have no network latency.
pkgload::load_all(".", quiet = TRUE)

cycle = function(n, local, reviewers = 2, file_count = 2, bytes = 256,
                 edited_fraction = 1, remaining = NULL) {
  counts = c(n, reviewers, file_count, bytes)
  stopifnot(length(counts) == 4L, all(is.finite(counts)), all(counts >= 1),
            all(counts == floor(counts)), reviewers < n, is.logical(local), length(local) == 1L,
            is.finite(edited_fraction), edited_fraction >= 0, edited_fraction <= 1)
  if (!is.null(remaining)) stopifnot(is.finite(remaining), remaining >= 0)
  slots = paste0("rev", seq_len(reviewers))
  cat(n, "students,", reviewers, "reviewers,", file_count, "files,",
      bytes, "bytes per binary file,", edited_fraction, "fraction editing work.R\n")
  withr::local_dir(withr::local_tempdir())
  roster = peer_roster_create(reviewers, paste0("user", seq_len(n)), seed = 42, write_csv = FALSE)
  repos = c(roster$user, paste0(roster$user, "-review"))
  fs::dir_create(file.path("server", repos))
  paths = c("work.R", sprintf("data-%d.bin", seq_len(file_count - 1L)))
  payload = rep_len(as.raw(0:255), bytes)
  for (i in seq_len(n)) {
    dir = file.path("server", roster$user[i])
    writeLines(paste("# submission", i), file.path(dir, paths[1]))
    for (name in paths[-1]) writeBin(payload, file.path(dir, name))
  }
  writeLines(peer_form_create_review(1, write_rmd = FALSE), "review.Rmd")
  writeLines(peer_form_create_rating("fairness", write_rmd = FALSE), "rating.Rmd")

  # The same directory tree backs the Contents API and the simulated checkouts.
  requests = c(trees = 0, reads = 0, writes = 0, lookups = 0, posts = 0)
  operations = c(clones = 0, updates = 0, tips = 0, commits = 0, pushes = 0)
  issues = list()
  failed = FALSE
  api = function(endpoint, repo, path = NULL, ...) {
    args = list(...)
    dir = file.path("server", repo)
    if (endsWith(endpoint, "/issues")) {
      if (startsWith(endpoint, "GET")) {
        requests["lookups"] <<- requests["lookups"] + 1
        if (is.null(issues[[repo]])) return(list())
        return(list(issues[[repo]]))
      }
      stopifnot(startsWith(endpoint, "POST"), is.null(issues[[repo]]))
      requests["posts"] <<- requests["posts"] + 1
      # Fail the last notification so both workflows have finished all uploads.
      if (!failed && length(issues) == 2*n - 1L) {
        failed <<- TRUE
        stop("Simulated return notification failure")
      }
      issues[[repo]] <<- c(args, list(number = 1L))
      return(issues[[repo]])
    }
    if (grepl("/git/trees/", endpoint, fixed = TRUE)) {
      requests["trees"] <<- requests["trees"] + 1
      paths = list.files(dir, recursive = TRUE)
      ids = unname(tools::md5sum(file.path(dir, paths)))
      sizes = file.size(file.path(dir, paths))
      return(list(tree = Map(function(path, sha, size) {
        list(path = path, type = "blob", sha = sha, size = size)
      }, paths, ids, sizes, USE.NAMES = FALSE)))
    }
    stopifnot(endsWith(endpoint, "/contents/:path"))
    file = file.path(dir, path)
    if (startsWith(endpoint, "GET")) {
      requests["reads"] <<- requests["reads"] + 1
      return(list(size = file.size(file), encoding = "base64",
                  content = paste(base64enc::base64encode(ghclass::read_bin_file(file)), collapse = "")))
    }
    stopifnot(startsWith(endpoint, "PUT"))
    requests["writes"] <<- requests["writes"] + 1
    if (file.exists(file)) stopifnot(identical(unname(tools::md5sum(file)), args$sha))
    fs::dir_create(dirname(file))
    writeBin(base64enc::base64decode(args$content), file)
    list(content = list(sha = unname(tools::md5sum(file))), commit = list(sha = "sent"))
  }
  # Split the batch to suppress ghclass's five-second delay in large classes.
  create = ghclass::issue_create
  unpaced = function(repo, title, body, labels, assignees) {
    unlist(lapply(split(seq_along(repo), ceiling(seq_along(repo) / 20)), function(i) {
      create(repo[i], title, body[i], labels, assignees[i])
    }), recursive = FALSE, use.names = FALSE)
  }

  # Stand in for a linear main branch, advancing on each publish or student edit.
  remote = stats::setNames(rep(1L, length(repos)), repos)
  heads = remote
  revision = function(x) sprintf("%040x", x)
  copy_tree = function(src, dest) {
    paths = list.files(src, recursive = TRUE)
    if (length(paths)) {
      fs::dir_create(unique(dirname(file.path(dest, paths))))
      fs::file_copy(file.path(src, paths), file.path(dest, paths), overwrite = TRUE)
    }
  }
  clone = function(repo, local_path, ...) {
    operations["clones"] <<- operations["clones"] + length(repo)
    vapply(basename(repo), function(name) {
      dir = file.path(local_path, name)
      fs::dir_create(dir)
      copy_tree(file.path("server", name), dir)
      dir
    }, character(1), USE.NAMES = FALSE)
  }
  testthat::local_mocked_bindings(
    ghclass_api_v3_req = api, issue_create = unpaced, status_msg = function(...) NULL,
    local_repo_clone = clone, .package = "ghclass"
  )
  if (local) {
    checkout = function(dir, repo, branch = NULL) {
      stopifnot(basename(dir) == basename(repo))
      list(branch = "main", revision = revision(heads[[basename(dir)]]))
    }
    testthat::local_mocked_bindings(
      peer_checkout = checkout,
      peer_update = function(dir, repo, state) {
        operations["tips"] <<- operations["tips"] + 1
        name = basename(dir)
        if (remote[[name]] != heads[[name]]) {
          operations["updates"] <<- operations["updates"] + 1
          copy_tree(file.path("server", name), dir)
          heads[[name]] <<- remote[[name]]
        }
        checkout(dir, repo)
      },
      peer_tip = function(dir, branch) {
        operations["tips"] <<- operations["tips"] + 1
        revision(remote[[basename(dir)]])
      },
      peer_commit = function(dir, paths, message) {
        operations["commits"] <<- operations["commits"] + 1
        name = basename(dir)
        heads[[name]] <<- heads[[name]] + 1L
        revision(heads[[name]])
      },
      peer_push = function(dir, branch) {
        operations["pushes"] <<- operations["pushes"] + 1
        name = basename(dir)
        copy_tree(dir, file.path("server", name))
        remote[[name]] <<- heads[[name]]
      },
      .package = "ghclasspeer"
    )
  }
  root = if (local) "checkout" else NULL
  times = numeric()
  phases = list()
  measure = function(phase, expr) {
    before = c(requests, operations)
    start = proc.time()[["elapsed"]]
    result = suppressMessages(force(expr))
    times[phase] <<- proc.time()[["elapsed"]] - start
    phases[[phase]] <<- c(requests, operations) - before
    result
  }
  if (local) {
    measure("clone", peer_sync("course", roster, root))
    baseline = measure("stage", peer_stage("course", roster, paths, root, "assigned",
                                           local_path_review = "review.Rmd", preview = FALSE))
    measure("assignment", peer_publish(baseline, root, "assign.rds", preview = FALSE))
  } else {
    measure("assignment", peer_assign("course", roster, paths, local_path_review = "review.Rmd"))
  }

  # The same subset edits the text file in each run. All reviewers fill in forms.
  complete = function(form, score) {
    lines = readLines(form)
    writeLines(sub("[INSERT SCORE]", score, lines, fixed = TRUE), form)
  }
  for (slot in slots) {
    users = roster$user[match(roster[[slot]], roster$user_random)]
    folders = file.path("server", paste0(users, "-review"), roster$user_random)
    for (i in seq_len(n)) {
      if (i <= round(n * edited_fraction)) {
        cat("# feedback", slot, "\n", file = file.path(folders[i], "work.R"), append = TRUE)
      }
      complete(file.path(folders[i], "review.Rmd"), i)
    }
  }
  if (local) {
    review_repos = paste0(roster$user, "-review")
    remote[review_repos] = remote[review_repos] + 1L
    measure("update_reviews", peer_sync("course", roster, root))
  }
  reviews = measure("reviews", {
    peer_score_review("course", roster, "review.Rmd", local_root = root, write_csv = FALSE)
  })
  if (local) {
    feedback = measure("restage", peer_stage("course", roster, paths, root, "returned",
                                              step = "return", form_review = "review.Rmd",
                                              local_path_rating = "rating.Rmd", preview = FALSE))
  }
  deliver = function(retry) {
    if (local) return(peer_publish(feedback, root, "return.rds", baseline = baseline,
                                   preview = FALSE))
    peer_return("course", roster, paths, "review.Rmd", "rating.Rmd", resume = retry)
  }
  failure = measure("return", tryCatch(deliver(FALSE), error = identity))
  stopifnot(failed, inherits(failure, "error"))
  previous = requests
  measure("retry", deliver(TRUE))
  extra = sum(requests - previous)
  stopifnot(requests["writes"] == previous["writes"], length(issues) == 2*n,
            requests["posts"] == 2*n + 1)
  for (slot in slots) {
    for (i in seq_len(n)) {
      complete(file.path("server", roster$user[i], slot, "rating.Rmd"), i %% 4 + 1L)
    }
  }
  if (local) {
    remote[roster$user] = remote[roster$user] + 1L
    measure("update_ratings", peer_sync("course", roster, root))
    stopifnot(operations["pushes"] == 2*n)
  }
  ratings = measure("ratings", {
    peer_score_rating("course", roster, "rating.Rmd", local_root = root, write_csv = FALSE)
  })

  for (slot in slots) {
    stopifnot(all(reviews[[paste0(slot, "_q1")]] == seq_len(n)))
    expected = match(roster$user_random, roster[[slot]]) %% 4 + 1L
    stopifnot(all(ratings[[paste0(slot, "_c1")]] == expected))
  }
  outputs = tools::md5sum(list.files("server", full.names = TRUE, recursive = TRUE))
  stopifnot(length(outputs) == n * (file_count + length(slots) * (2 * file_count + 3)), !anyNA(outputs))
  files = setdiff(list.files(recursive = TRUE, all.files = TRUE), names(outputs))
  recipients = vapply(issues, function(issue) as.character(issue$assignees), character(1))
  stopifnot(all(recipients == sub("-review$", "", names(recipients))))
  cat(n, if (local) "local" else "API", sum(times), "seconds,", sum(file.size(files)),
      "workspace bytes,", sum(requests), "requests including", extra, "on retry\n")
  counts = do.call(rbind, phases)
  totals = rowSums(counts[, names(requests), drop = FALSE])
  stopifnot(sum(totals) == sum(requests))
  print(data.frame(seconds = times, REST = totals, counts))
  if (!is.null(remaining)) {
    over = which(cumsum(totals) > remaining)
    cat("Remaining request budget", remaining,
        if (length(over)) paste("first exceeded during", names(over)[1]) else "covers this simulation",
        "\n")
  }
  list(reviews = reviews, ratings = ratings, outputs = outputs, recipients = recipients[repos])
}

compare_cycle = function(n, ...) {
  api = cycle(n, FALSE, ...)
  local = cycle(n, TRUE, ...)
  stopifnot(identical(api, local))
  cat(n, "students: scores, recipient mapping and file checksums agree.\n")
}

if (sys.nframe() == 0L) {
  args = commandArgs(trailingOnly = TRUE)
  if (!length(args)) {
    for (n in c(100, 300)) compare_cycle(n)
  } else {
    if (!length(args) %in% 5:6) {
      stop("Expected students, reviewers, files, bytes per binary, edit fraction and optional remaining requests")
    }
    do.call(compare_cycle, as.list(as.numeric(args)))
  }
}
