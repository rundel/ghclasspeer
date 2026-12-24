#' Publish staged peer review files to synchronized repositories
#'
#' Use dedicated, private staging directories and save the complete manifests
#' with `saveRDS()`. Keep manifests and the progress file outside repositories.
#' Reuse exactly the same arguments and ledger after a failed push or issue.
#' Only a clean checkout matching the expected origin and revision can proceed.
#' Interrupted local edits require inspection before retrying.
#'
#' @details For nested projects, give `peer_stage()` explicit relative file
#'   paths such as `c("project/work.R", "project/data/input.csv")`. Publication
#'   preserves these paths under the anonymous folder. It groups assignment
#'   files in one destination commit without transferring source history.
#'   The selected contents and filenames can still identify students.
#'
#' @param manifest Unmodified result of [peer_stage()] with `preview = FALSE`.
#' @param local_root Directory managed by [peer_sync()].
#' @param ledger Path to a private RDS progress file, unique to this publication.
#' @param baseline For returns, the original assignment manifest. Keep its
#'   staged files intact to provide the exact baseline for feedback diffs.
#' @param branch Expected destination branch. Defaults to the tracked branch.
#' @param notify Open an issue after each confirmed push. Set to `FALSE`
#'   to defer notifications until a later call with the same ledger.
#' @param preview Only check the plan and remote revisions. Set to `FALSE`
#'   to commit and push selected files and optionally notify recipients.
#' @param assigned Optional usernames eligible for issue assignment. The default
#'   assigns all recipients. Others receive an unassigned issue in their repo.
#' @return A data frame with destination, branch, revision and issue progress.
#' @export
peer_publish = function(manifest, local_root, ledger, baseline = NULL, branch = NULL,
                        notify = TRUE, preview = TRUE, assigned = NULL) {
  ghclass::arg_is_chr_scalar(local_root, ledger)
  ghclass::arg_is_chr_scalar(branch, allow_null = TRUE)
  ghclass::arg_is_chr(assigned, allow_null = TRUE)
  ghclass::arg_is_lgl_scalar(notify, preview)
  root = as.character(fs::path_real(local_root))
  ledger = file.path(fs::path_real(dirname(ledger)), basename(ledger))
  plan = peer_packets(manifest, root, ledger)
  info = attr(manifest, "publication")
  if (info$step == "return") {
    base = peer_packets(baseline, root, ledger)
    original = attr(baseline, "publication")
    if (original$step != "assign" || !identical(original$pairing, info$pairing)) {
      cli::cli_abort("Return requires the original assignment for the same roster.")
    }
    idx = match(info$relative, baseline$destination)
    need = plan$category == "assignment"
    if (anyNA(idx[need]) || any(base$category[idx[need]] != "assignment")) {
      cli::cli_abort("Missing original assignment files for this return.")
    }
    plan$original[need] = base$file[idx[need]]
    plan$changed[need] = manifest$source_md5[need] != baseline$source_md5[idx[need]]
  } else if (!is.null(baseline)) {
    cli::cli_abort("Use {.arg baseline} only for returns.")
  }
  key = digest::digest(list(attr(manifest, "fingerprint"), attr(baseline, "fingerprint"),
                            root, branch, assigned), algo = "sha256")
  if (fs::is_link(ledger) || fs::path_has_parent(ledger, root) ||
      !grepl("[.]rds$", ledger, ignore.case = TRUE)) {
    cli::cli_abort("Use a private .rds ledger outside the checkouts.")
  }
  if (!preview) {
    lock = paste0(ledger, ".lock")
    if (!dir.create(lock, showWarnings = FALSE, mode = "0700")) {
      cli::cli_abort("Publication locked. Check {.file {lock}} before retrying.")
    }
    on.exit(if (dir.exists(lock)) fs::dir_delete(lock), add = TRUE)
  }
  repos = unique(plan$repo)
  progress = data.frame(repo = repos, branch = NA_character_, start = NA_character_,
                        revision = NA_character_, phase = "new", issue = NA_real_,
                        stringsAsFactors = FALSE)
  if (file.exists(ledger)) {
    saved = readRDS(ledger)
    if (!identical(saved$key, key) || !identical(saved$progress$repo, repos)) {
      cli::cli_abort("Ledger belongs to a different publication.")
    }
    progress = saved$progress
  }
  checkpoint = function() {
    tmp = tempfile(tmpdir = dirname(ledger))
    saveRDS(list(key = key, progress = progress), tmp, compress = FALSE)
    Sys.chmod(tmp, "0600")
    fs::file_move(tmp, ledger)
  }

  for (i in seq_along(repos)) {
    if (progress$phase[i] == "notified" || (!notify && progress$phase[i] == "pushed")) next
    repo = repos[i]
    files = plan[plan$repo == repo, ]
    dir = file.path(root, basename(repo))
    state = peer_checkout(dir, repo, branch)
    tip = peer_tip(dir, state$branch)
    peer_stage_check(dir, files$path)
    paths = file.path(dir, files$path)
    if (progress$phase[i] == "new") {
      if (any(file.exists(paths))) cli::cli_abort("Existing destination files in {.val {repo}}.")
      progress$branch[i] = state$branch
      progress$start[i] = progress$revision[i] = state$revision
    }
    if (!identical(state$revision, progress$revision[i]) ||
        !identical(state$branch, progress$branch[i]) ||
        !((progress$phase[i] != "pushed" && tip == progress$start[i]) ||
          (progress$phase[i] %in% c("committed", "pushed") && tip == state$revision))) {
      cli::cli_abort("Unexpected revision in {.val {repo}}. Inspect the checkout and remote.")
    }
    if (preview) next
    edits = files$category == "assignment" & info$step == "return"
    if (progress$phase[i] == "new" && any(edits)) {
      fs::dir_create(unique(dirname(paths[edits])))
      fs::file_copy(files$original[edits], paths[edits])
      progress$revision[i] = peer_commit(dir, files$path[edits], "Add original submissions")
      progress$phase[i] = "baseline"
      checkpoint()
    }
    if (progress$phase[i] %in% c("new", "baseline")) {
      if (any(edits) && !identical(unname(tools::md5sum(paths[edits])),
                                   unname(tools::md5sum(files$original[edits])))) {
        cli::cli_abort("Baseline changed in {.val {repo}}.")
      }
      add = !edits
      if (any(add)) {
        fs::dir_create(unique(dirname(paths[add])))
        fs::file_copy(files$file[add], paths[add])
      }
      change = edits & files$changed
      if (any(change)) fs::file_copy(files$file[change], paths[change], overwrite = TRUE)
      if (any(add | change)) {
        message = if (any(edits)) "Return peer feedback" else "Assign peer reviews"
        progress$revision[i] = peer_commit(dir, files$path[add | change], message)
      }
      progress$phase[i] = "committed"
      checkpoint()
    }
    revision = progress$revision[i]
    if (progress$phase[i] == "committed") {
      if (tip != revision) peer_push(dir, state$branch)
      tip = peer_tip(dir, state$branch)
      if (tip != revision) cli::cli_abort("Push unconfirmed in {.val {repo}}.")
      progress$phase[i] = "pushed"
      checkpoint()
    }
    if (notify) {
      if (progress$phase[i] != "pushed" || tip != revision) {
        cli::cli_abort("Cannot verify publication in {.val {repo}}.")
      }
      files$commit_sha[files$changed] = revision
      user = unique(files$user)
      if (!is.null(assigned)) user = intersect(user, assigned)
      marker = digest::digest(list(repo, state$branch, revision, info$step), algo = "sha256")
      progress$issue[i] = peer_notify(repo, state$branch, info$step, user, files, marker)
      progress$phase[i] = "notified"
      checkpoint()
    }
  }
  progress
}

peer_packets = function(manifest, root, ledger) {
  info = attr(manifest, "publication")
  if (is.null(info) || !identical(attr(manifest, "fingerprint"),
      digest::digest(list(manifest$destination, manifest$source_md5, info), algo = "sha256"))) {
    cli::cli_abort("Supply an unmodified manifest from {.code peer_stage(preview = FALSE)}.")
  }
  if (fs::is_link(info$root) || fs::path_has_parent(info$root, root) ||
      fs::path_has_parent(root, info$root) || fs::path_has_parent(ledger, info$root)) {
    cli::cli_abort("Keep staged files, checkouts and ledger separate.")
  }
  targets = manifest$destination
  peer_stage_check(info$root, targets)
  files = file.path(info$root, targets)
  if (!identical(unname(tools::md5sum(files)), manifest$source_md5)) {
    cli::cli_abort("Staged files have changed since staging.")
  }
  path = sub("^[^/]+/", "", targets)
  tibble::tibble(repo = paste0(info$org, "/", sub("/.*", "", targets)),
                 user = info$recipient, path = path, file = files, original = NA_character_,
                 target_folder = sub("/.*", "", path), category = info$category,
                 changed = FALSE, previous_edit = FALSE, commit_sha = NA_character_)
}

peer_commit = function(dir, paths, message) {
  gert::git_add(paths, repo = I(dir))
  status = gert::git_status(repo = I(dir))
  if (!all(status$staged) || !setequal(status$file, paths)) {
    cli::cli_abort("Unexpected staged files in {.file {dir}}. Inspect before continuing.")
  }
  gert::git_commit(message, repo = I(dir))
}

peer_push = function(dir, branch) {
  result = ghclass::local_repo_push(dir, branch = branch, force = FALSE)
  if (length(result) != 1L || !is.null(result[[1]]$error)) {
    cli::cli_abort("Push failed in {.file {dir}}. Retry using the same ledger.")
  }
}
