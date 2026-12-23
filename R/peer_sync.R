#' Synchronize local copies of author and review repositories
#'
#' Checks all existing folders before cloning or updating any repositories.
#' Uses Git transport through ghclass and gert. Configure Git credentials
#' with access to the private repositories. This function never pushes,
#' switches branches, or creates merge commits. A failure during transfer
#' can leave earlier repositories synchronized. Retry after fixing the error.
#'
#' @inheritParams peer_assign
#' @param local_root Private directory containing one folder per repository.
#'   Created if missing. Use a dedicated directory outside any course repository.
#' @param branch Branch required in every repository. With `NULL`, new clones
#'   use the remote default and existing checkouts keep their current branch.
#'   Each branch must track the same branch name on `origin`.
#' @return A tibble with the full repository name, directory, branch, revision
#'   and action (`cloned`, `updated` or `unchanged`) for every repository.
#' @export
peer_sync = function(org, roster, local_root, prefix = "", suffix = "", branch = NULL) {
  ghclass::arg_is_chr_scalar(org, local_root, prefix, suffix)
  ghclass::arg_is_chr_scalar(branch, allow_null = TRUE)
  if (!nzchar(local_root) || fs::link_exists(local_root) ||
      (!is.null(branch) && !nzchar(branch))) {
    cli::cli_abort("Supply an ordinary snapshot directory and a nonempty branch name.")
  }
  tags = format_rev(prefix, suffix)
  rows = peer_roster_expand(org, roster, prefix, suffix, tags$prefix_review, tags$suffix_review)
  repos = unique(c(rows$repo_aut, rows$repo_rev_review))
  folders = ghclass::get_repo_name(repos)
  if (any(tolower(folders) %in% c(".", "..", ".git"))) {
    cli::cli_abort("Invalid repository folder name.")
  }
  fs::dir_create(local_root, mode = "0700")
  root = as.character(fs::path_real(local_root))
  dirs = file.path(root, folders)
  if (any(fs::link_exists(dirs))) cli::cli_abort("Repository folders cannot be symbolic links.")
  existing = lapply(seq_along(repos), function(i) {
    if (file.exists(dirs[i])) peer_checkout(dirs[i], repos[i], branch)
  })

  purrr::map_dfr(seq_along(repos), function(i) {
    repo = repos[i]
    dir = dirs[i]
    before = existing[[i]]
    if (is.null(before)) {
      if (file.exists(dir) || fs::link_exists(dir)) cli::cli_abort("Unexpected folder {.file {dir}}.")
      clone = ghclass::local_repo_clone(repo, local_path = root, branch = branch)
      if (length(clone) != 1L || is.na(clone)) cli::cli_abort("Failed to clone {.val {repo}}.")
      state = peer_checkout(dir, repo, branch)
      action = "cloned"
    } else {
      state = peer_update(dir, repo, before)
      action = if (identical(state$revision, before$revision)) "unchanged" else "updated"
    }
    tibble::tibble(repo = repo, dir = dir, branch = state$branch,
                   revision = state$revision, action = action)
  })
}

peer_checkout = function(dir, repo, branch = NULL) {
  metadata = file.path(dir, ".git")
  if (!dir.exists(metadata) || fs::link_exists(dir) || fs::link_exists(metadata) ||
      fs::path_real(gert::git_find(dir)) != fs::path_real(dir)) {
    cli::cli_abort("Expected a repository rooted at {.file {dir}}.")
  }
  # AsIs disables gert's upward search for parent repositories.
  path = I(dir)
  info = gert::git_info(repo = path)
  current = info$shorthand
  if (isTRUE(info$bare) || length(current) != 1L || is.na(current) || !nzchar(current) ||
      current == "HEAD" ||
      !identical(info$head, paste0("refs/heads/", current)) ||
      !identical(info$upstream, paste0("origin/", current)) ||
      (!is.null(branch) && !identical(branch, current))) {
    cli::cli_abort("Unexpected branch or upstream in {.file {dir}}.")
  }
  remotes = gert::git_remote_list(repo = path)
  origin = remotes$url[remotes$name == "origin"]
  host = sub("^(https://[^/]+).*$", "\\1", Sys.getenv("GITHUB_API_URL", "https://api.github.com"))
  if (identical(host, "https://api.github.com")) host = "https://github.com"
  domain = sub("^https://", "", host)
  allowed = paste0(c(paste0(host, "/"), paste0("git@", domain, ":"),
                     paste0("ssh://git@", domain, "/")), repo)
  settings = gert::git_config(repo = path)
  config = tolower(settings$name)
  # Permit the common HTTPS to SSH rewrite only for this exact host.
  rewrite = grepl("^url[.].*[.](push)?insteadof$", config)
  if (any(rewrite) && !is.null(settings$value)) {
    safe = settings$name == paste0("url.git@", domain, ":.insteadof") &
      settings$value == paste0(host, "/")
    rewrite = rewrite & !safe
  }
  if (length(origin) != 1L || !tolower(origin) %in% tolower(c(allowed, paste0(allowed, ".git"))) ||
      sum(config == "remote.origin.url") > 1L ||
      any(config %in% c("remote.origin.pushurl", "core.worktree")) ||
      any(rewrite)) {
    cli::cli_abort("Unexpected origin or URL override for {.val {repo}} in {.file {dir}}.")
  }
  if (nrow(gert::git_status(repo = path)) > 0L) {
    cli::cli_abort("Uncommitted changes in {.file {dir}}.")
  }
  list(branch = current, revision = gert::git_commit_id(repo = path))
}

peer_tip = function(dir, branch) {
  refs = gert::git_remote_ls(remote = "origin", repo = I(dir), verbose = FALSE)
  tip = refs$oid[refs$ref == paste0("refs/heads/", branch)]
  if (length(tip) != 1L || is.na(tip) || !nzchar(tip)) {
    cli::cli_abort("Cannot verify remote branch {.val {branch}} in {.file {dir}}.")
  }
  tip
}

peer_update = function(dir, repo, state) {
  branch = state$branch
  tip = peer_tip(dir, branch)
  if (identical(tip, state$revision)) return(state)
  path = I(dir)
  ref = paste0("refs/remotes/origin/", branch)
  gert::git_fetch(remote = "origin", repo = path, verbose = FALSE,
                  refspec = paste0("refs/heads/", branch, ":", ref))
  if (!identical(tip, gert::git_commit_id(ref = ref, repo = path)) ||
      !identical(state, peer_checkout(dir, repo, branch))) {
    cli::cli_abort("Repository {.val {repo}} changed during synchronization. Retry.")
  }
  if (!identical(gert::git_merge_analysis(ref = tip, repo = path), "fastforward")) {
    cli::cli_abort("Cannot fast-forward {.val {repo}}. Inspect the local and remote changes.")
  }
  gert::git_branch_fast_forward(ref = tip, repo = path)
  updated = peer_checkout(dir, repo, branch)
  if (!identical(updated$revision, tip)) cli::cli_abort("Failed to update {.val {repo}}.")
  updated
}
