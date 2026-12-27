# Checks on what the user passed in. They run before the first request, so a
# mistake never leaves some repositories changed and others not.

check_string <- function(x, name, empty = FALSE, hint = NULL, call = parent.frame()) {
  if (!is.character(x) || length(x) != 1 || is.na(x)) {
    cli::cli_abort(c("{.arg {name}} must be a single string.", i = hint), call = call)
  }
  if (!empty && !nzchar(trimws(x))) {
    cli::cli_abort("{.arg {name}} must not be empty.", call = call)
  }
}

# Paths in a repository, which can't be those of a folder or in Windows style
check_paths <- function(x, name, call = parent.frame()) {
  wrong <- grep("^$|^/|/$|\\\\", x, value = TRUE)
  if (length(wrong) > 0) {
    cli::cli_abort(c(
      "{.arg {name}} needs the path of a file in the repository, not {.val {wrong}}.",
      i = "Use forward slashes, with none at the start or end, as in {.val .github/workflows/ci.yml}."
    ), call = call)
  }
}

check_repos <- function(repos, columns = "full_name", call = parent.frame()) {
  missing <- setdiff(columns, names(repos))
  if (!is.data.frame(repos) || length(missing) > 0) {
    cli::cli_abort(c(
      "{.arg repos} must be a data frame with {?a column/columns} {.val {columns}}.",
      i = "{.fn repos} returns one, and you can filter it before you pass it on."
    ), call = call)
  }
}

# Every element has to be "local file" = "path in the repository"
is_mapping <- function(x) {
  !is.null(names(x)) && all(names(x) != "") &&
    all(vapply(x, function(path) is.character(path) && length(path) == 1 && !is.na(path), NA))
}

# A mapping can come from file_mapping() or be any named list or vector of paths
check_mapping <- function(mapping, call = parent.frame()) {
  if (length(mapping) == 0) {
    cli::cli_abort("{.arg file_mapping} is empty, so there is nothing to deploy.", call = call)
  }
  if (!is_mapping(mapping)) {
    cli::cli_abort(c(
      "{.arg file_mapping} must be a named list of paths.",
      i = "Each name is a local file and each value its path in the repository. {.fn file_mapping} builds one."
    ), call = call)
  }

  sources <- names(mapping)
  if (any(dir.exists(sources))) {
    cli::cli_abort(c(
      "{.arg file_mapping} has a directory where it needs a file: {.file {sources[dir.exists(sources)]}}",
      i = "Use the {.arg dir} argument of {.fn file_mapping} to map what is inside it."
    ), call = call)
  }
  if (!any(file.exists(sources))) {
    cli::cli_abort("None of the local files in {.arg file_mapping} exist.", call = call)
  }

  check_paths(unlist(mapping), "file_mapping", call = call)
  shared <- repeated(unlist(mapping))
  if (length(shared) > 0) {
    cli::cli_abort(
      "{.arg file_mapping} sends more than one local file to {.file {shared}}.",
      call = call
    )
  }
}

repeated <- function(x) unique(x[duplicated(x)])
