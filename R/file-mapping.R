#' Create a file mapping for multi-repository deployment
#'
#' A file mapping says which local file goes to which path in each repository.
#' Name the files one by one, point at a directory, or do both. Pass the result
#' to [pr_create()].
#'
#' @section Mapping a directory:
#'
#' Every file under `dir` gets a target path made from three parts:
#'
#' 1. `target_prefix`, exactly as you wrote it. End it with a slash to make it a
#'    folder: `".github/workflows/"`.
#' 2. The file's folders below `dir`, if `preserve_structure = TRUE`.
#' 3. The file's name.
#'
#' Without `preserve_structure`, two files with the same name in different
#' folders end up on the same path. You are told when that happens, and
#' [pr_create()] will not accept the mapping.
#'
#' Hidden files, those with a dot at the start of their name or folder, are left
#' out unless `hidden = TRUE`. That keeps files like `.Renviron` from being
#' deployed by accident, but it also leaves out `.lintr` or `.github/`, so you are
#' told how many there were. The contents of `.git/` and `.DS_Store` files are
#' never included.
#'
#' If you also name a file from `dir` yourself, your target path is the one that
#' counts.
#'
#' @param ... Named arguments where names are local file paths and values are repository paths
#' @param dir Character string specifying a directory to search for files, including
#'   its subdirectories. Default is NULL.
#' @param pattern Character string with a regular expression that file names in `dir` must match.
#'   Default is NULL (every file).
#' @param target_prefix Character string to put in front of the target path of files from `dir`. Default is "".
#' @param preserve_structure Logical indicating whether to preserve directory structure in target. Default is FALSE.
#' @param hidden Logical indicating whether to include hidden files from `dir`. Default is FALSE.
#' @param quiet Logical; if TRUE, suppresses information messages. Default is FALSE.
#'
#' @return
#' Returns an object of class `"file_mapping"` (which is just a marked up `"list"`) containing:
#'
#' - A named list where each entry maps a local file path (name) to a target repository path (value)
#' - Each key is the full path to a local file
#' - Each value is the corresponding path where the file should be placed in repositories
#'
#' @seealso [`print.file_mapping()`] to display the mapping in a formatted way.
#'
#' @export
#'
#' @examples
#' # Map individual files with explicit source-to-target paths
#' mapping <- file_mapping(
#'   "local/path/ci.yml" = ".github/workflows/ci.yml",
#'   "local/path/lint.R" = ".lintr"
#' )
#'
#' # A small directory of templates to map
#' templates <- file.path(tempdir(), "templates")
#' dir.create(file.path(templates, "R"), recursive = TRUE)
#' file.create(file.path(templates, c("check.yml", "R/utils.R")))
#'
#' # Send every YAML file to the workflows folder
#' file_mapping(
#'   dir = templates,
#'   pattern = "\\.ya?ml$",
#'   target_prefix = ".github/workflows/"
#' )
#'
#' # Mirror the directory, folders included
#' file_mapping(dir = templates, preserve_structure = TRUE)
#'
#' # Mirror it, but choose the path of one file yourself
#' mapping <- list("tools/utils.R")
#' names(mapping) <- file.path(templates, "R/utils.R")
#' do.call(file_mapping, c(mapping, dir = templates, preserve_structure = TRUE))
#'
#' unlink(templates, recursive = TRUE)
file_mapping <- function(..., dir = NULL, pattern = NULL,
                         target_prefix = "", preserve_structure = FALSE,
                         hidden = FALSE, quiet = FALSE) {
  mapping <- list(...)
  if (length(mapping) > 0 && !is_mapping(mapping)) {
    cli::cli_abort(c(
      "Every file in {.arg ...} must be named.",
      i = "For example, {.code file_mapping(\"local/ci.yml\" = \".github/workflows/ci.yml\")}."
    ))
  }

  if (!is.null(dir)) {
    if (!dir.exists(dir)) {
      cli::cli_abort("Directory does not exist: {.file {dir}}")
    }
    paths <- files_in(dir, pattern, hidden)
    kept <- if (preserve_structure) paths else basename(paths)
    from_dir <- lapply(kept, function(path) paste0(target_prefix, path))
    names(from_dir) <- file.path(sub("/+$", "", dir), paths)

    named <- full_path(as.character(names(mapping)))
    is_named <- function(paths) full_path(file.path(dir, paths)) %in% named
    mapping <- c(mapping, from_dir[!is_named(paths)])

    if (!quiet) {
      every <- files_in(dir, pattern, hidden = TRUE)
      left_out <- sum(!every %in% paths & !is_named(every))
      if (left_out > 0) {
        cli::cli_alert_info(
          "Left out {left_out} hidden file{?s}. To include {?it/them}, use {.code hidden = TRUE}."
        )
      }
      if (length(paths) == 0) {
        cli::cli_alert_warning("No files found in directory {.file {dir}}")
      }
    }
  }

  if (!quiet) {
    sources <- as.character(names(mapping))
    for (source in sources[!file.exists(sources)]) {
      cli::cli_alert_warning("Local file does not exist: {.file {source}}")
    }
    shared <- repeated(unlist(mapping))
    if (length(shared) > 0) {
      cli::cli_alert_warning("More than one file would land on the same path: {.file {shared}}")
      if (!is.null(dir) && !preserve_structure) {
        cli::cli_alert_info("To keep their folders, use {.code preserve_structure = TRUE}")
      }
    }
    cli::cli_alert_info("Created file mapping with {length(mapping)} file{?s}")
  }

  class(mapping) <- c("file_mapping", "list")
  mapping
}

# Paths relative to `dir`. What git and macOS keep there is never worth deploying.
# In a submodule, `.git` is a file rather than a folder.
files_in <- function(dir, pattern, hidden) {
  paths <- list.files(dir, pattern = pattern, recursive = TRUE, all.files = hidden)
  paths[!grepl("(^|/)([.]git(/|$)|[.]DS_Store$)", paths)]
}

# One way to write each path, so that "./a/b" and "a/b" are the same file. Only
# folders are resolved, because a link to a file can go to a place of its own.
full_path <- function(x) {
  file.path(normalizePath(dirname(x), mustWork = FALSE), basename(x))
}

#' Print method for file_mapping objects
#'
#' This method provides a formatted display of file mappings, showing the relationship between
#' local files and their target repository paths with visual indicators for file existence.
#'
#' @param x An object of class `"file_mapping"` as returned by `file_mapping()`
#' @param max_files Maximum number of files to display. Default is 20.
#' @param ... Additional arguments passed to other print methods (not used)
#'
#' @return
#' Invisibly returns the original `file_mapping` object unchanged, allowing for
#' chained operations.
#'
#' Displays a formatted representation of the mapping to the console, including:
#'
#' - Total count of mapped files
#' - Source-to-target mapping for each file (limited by `max_files`)
#' - A tick for each local file that exists and a cross for each that is missing
#'
#' @export
#'
#' @examples
#' # Create and display a mapping
#' mapping <- file_mapping(
#'   "R/functions.R" = "R/utils.R",
#'   "ci.yml" = ".github/workflows/ci.yml",
#'   quiet = TRUE
#' )
#' print(mapping)
#'
#' # Control how many files are displayed
#' print(mapping, max_files = 1)
print.file_mapping <- function(x, max_files = 20, ...) {
  cli::cli_h2("File Mapping")
  if (length(x) == 0) {
    cli::cli_alert_warning("No files in mapping")
    return(invisible(x))
  }

  cli::cli_text("{length(x)} file{?s} mapped for deployment")
  for (i in seq_len(min(length(x), max_files))) {
    source <- names(x)[i]
    found <- file.exists(source)
    show <- if (found) cli::cli_alert_success else cli::cli_alert_danger
    show("{.file {source}} {cli::symbol$arrow_right} {.path {x[[i]]}}{if (!found) ' (local file not found)'}")
  }
  if (length(x) > max_files) {
    cli::cli_alert_info("... and {length(x) - max_files} more file{?s} not shown")
  }
  invisible(x)
}
