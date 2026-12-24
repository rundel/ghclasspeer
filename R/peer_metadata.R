# Remove whole YAML fields on the distribution copy. Reserializing student
# YAML can change scalar types, custom tags and the spelling of expressions.
peer_without_fields = function(content, path, fields, remove = TRUE) {
  bytes = peer_bytes(content)
  invalid = function() {
    cli::cli_abort("Inspect malformed or unsupported YAML in {.file {path}} before distribution.")
  }
  if (any(bytes == as.raw(0))) invalid()
  text = rawToChar(bytes)
  if (!validUTF8(text)) invalid()
  Encoding(text) = "UTF-8"
  lines = strsplit(text, "(?<=\\n)", perl = TRUE)[[1]]
  clean = trimws(lines)
  if (length(clean)) clean[1] = trimws(sub("^\ufeff", "", clean[1]))
  start = which(nzchar(clean))[1]
  if (is.na(start) || !grepl("^---([[:space:]]|$)", clean[start])) return(content)
  if (!grepl("^---([[:space:]]+#.*)?$", clean[start])) invalid()
  end = which(seq_along(lines) > start & grepl("^(---|[.]{3})[[:space:]]*$", lines))[1]
  if (is.na(end)) invalid()
  header = lines[seq_along(lines) > start & seq_along(lines) < end]
  parse_fields = function(x) {
    value = tryCatch(
      yaml::yaml.load(paste0(x, collapse = ""), eval.expr = FALSE),
      error = function(e) invalid()
    )
    if (!is.null(value) && (!is.list(value) || is.null(names(value)))) invalid()
    value
  }
  values = parse_fields(header)
  matched = tolower(names(values)) %in% fields
  if (!any(matched)) return(content)
  found = names(values)[matched]
  if (!remove) {
    cli::cli_warn("Keeping identifying YAML {.val {found}} in {.file {path}}.")
    return(content)
  }

  # Unindented list items belong to the preceding field. Re-parse and
  # compare the rest to reject ambiguous boundaries, aliases and flow maps.
  keys = which(grepl("^[^[:space:]#-]", header))
  labels = tolower(sub("[[:space:]]*:.*$", "", trimws(header[keys])))
  labels = gsub("^[\"']|[\"']$", "", labels)
  drop = which(labels %in% fields)
  if (length(drop) != length(found)) invalid()
  next_key = c(keys[-1], length(header) + 1L)
  indices = unlist(lapply(drop, function(i) seq.int(keys[i], next_key[i] - 1L)))
  expected = values[!matched]
  remaining = parse_fields(header[-indices])
  if (length(expected) != length(remaining) ||
      (length(expected) && !identical(expected, remaining))) invalid()
  cli::cli_alert_info("Removing YAML {.val {found}} from the copy of {.file {path}}.")
  charToRaw(paste0(lines[-(start + indices)], collapse = ""))
}

peer_submission = function(files, repo, strip_author) {
  for (name in names(files)) {
    if (tolower(fs::path_ext(name)) %in% c("rmd", "qmd")) {
      files[[name]] = peer_without_fields(files[[name]], file.path(repo, name),
                                          c("author", "authors"), strip_author)
    }
  }
  files
}
