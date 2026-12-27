#' Retrieve the content of a file from a GitHub repository
#'
#' This function fetches a file from a GitHub repository and returns its content and SHA.
#' If the file cannot be retrieved, it returns NULL and says why.
#'
#' @param repo Character string specifying the full name of the repository (format: "owner/repo")
#' @param path Character string specifying the path to the file within the repository
#' @param ref Character string specifying the branch name, tag, or commit SHA. Default is NULL (uses default branch).
#' @param quiet Logical; if TRUE, says nothing when the file cannot be retrieved. Default is FALSE.
#'
#' @return
#' When successful, returns a `list` with two elements:
#'
#' \describe{
#'   \item{content}{Character string containing the decoded file content}
#'   \item{sha}{Character string with the file's blob SHA for use in update operations}
#' }
#'
#' When the file cannot be retrieved, returns `NULL`. That covers files that do
#' not exist, files you have no access to, and binary files, which have no text
#' to return.
#'
#' @export
#'
#' @examplesIf interactive()
#' # Get content from default branch
#' file_info <- file_content("username/repository", "path/to/file.R")
#' if (!is.null(file_info)) {
#'   # Access the content and SHA
#'   content <- file_info$content
#'   sha <- file_info$sha
#' }
#'
#' # Get content from specific branch
#' file_info <- file_content("username/repository", "path/to/file.R", ref = "develop")
#'
#' # Return NULL without a message when the file isn't there
#' file_info <- file_content("username/repository", "path/to/file.R", quiet = TRUE)
file_content <- function(repo, path, ref = NULL, quiet = FALSE) {
  tryCatch(
    {
      file <- remote_file(repo, path, ref)
      if (is.null(file)) cli::cli_abort("Not found")
      raw <- remote_raw(repo, file)
      if (any(raw == 0)) cli::cli_abort("It is a binary file, so it has no text")

      content <- rawToChar(raw)
      if (validUTF8(content)) Encoding(content) <- "UTF-8"
      list(content = content, sha = file$sha)
    },
    error = function(e) {
      if (!quiet) {
        cli::cli_alert_warning(
          "Could not fetch file {.file {path}} from {.val {repo}}: {error_text(e)}"
        )
      }
      NULL
    }
  )
}

#' Create or update a file in a GitHub repository
#'
#' This function creates a new file or updates an existing file in a GitHub repository.
#' For updating existing files, the SHA of the current file must be provided.
#'
#' @param repo Character string specifying the full name of the repository (format: "owner/repo")
#' @param path Character string specifying the path to the file within the repository
#' @param content Character string with the new content of the file. If you have a
#'   vector of lines, join them first with `paste(lines, collapse = "\n")`.
#' @param message Character string with the commit message
#' @param branch Character string specifying the branch name. Default is NULL (uses default branch).
#' @param sha Character string with the blob SHA of the file being replaced. Required for updating
#'   existing files; omit for creating new files. Default is NULL.
#' @param quiet Logical; if TRUE, says nothing on success. Failures are always reported.
#'   Default is FALSE.
#'
#' @return
#' When successful, returns a `list` containing the GitHub API response with details about the commit,
#' including:
#'
#' \describe{
#'   \item{content}{Information about the updated file}
#'   \item{commit}{Details about the created commit}
#' }
#'
#' When the operation fails (e.g., permission issues, invalid SHA), returns `NULL`.
#'
#' @export
#'
#' @examplesIf interactive()
#' # Create a new file
#' result <- file_update(
#'   repo = "username/repository",
#'   path = "path/to/new_file.R",
#'   content = "# New R script\n\nprint('Hello world')",
#'   message = "Add new script file"
#' )
#' # Check if operation was successful
#' if (!is.null(result)) {
#'   # Access commit information
#'   commit_sha <- result$commit$sha
#' }
#'
#' # Update an existing file (requires SHA)
#' file_info <- file_content("username/repository", "path/to/existing_file.R")
#' if (!is.null(file_info)) {
#'   result <- file_update(
#'     repo = "username/repository",
#'     path = "path/to/existing_file.R",
#'     content = "# Updated content\n\nprint('Hello updated world')",
#'     message = "Update file content",
#'     sha = file_info$sha
#'   )
#' }
file_update <- function(repo, path, content, message, branch = NULL, sha = NULL, quiet = FALSE) {
  check_string(path, "path")
  check_paths(path, "path")
  check_string(
    content, "content",
    empty = TRUE,
    hint = "Join a vector of lines with {.code paste(lines, collapse = \"\\n\")}."
  )
  creating <- is.null(sha)

  result <- tryCatch(
    put_file(repo, path, charToRaw(enc2utf8(content)), message, branch = branch, sha = sha),
    error = function(e) {
      cli::cli_alert_danger(
        "Error {if (creating) 'creating' else 'updating'} file {.file {path}} in {.val {repo}}: {error_text(e)}"
      )
      NULL
    }
  )
  if (!is.null(result) && !quiet) {
    cli::cli_alert_success(
      "{if (creating) 'Created' else 'Updated'} file {.file {path}} in {.val {repo}}"
    )
  }
  result
}

#' Deploy a file to multiple GitHub repositories
#'
#' Commits one local file to the same path in many repositories, straight to a
#' branch. Only repositories where the file is missing or different get a
#' commit, so it is safe to run the same call again. To put the change up for
#' review instead, use [pr_create()].
#'
#' Repositories are handled one at a time. If GitHub refuses the change in one of
#' them, its row in the result says why and the others go ahead.
#'
#' @param source_file Character string specifying the local file path to deploy.
#'   Any kind of file works, and it arrives byte for byte.
#' @param target_path Character string specifying the path in the repositories where the file should be placed,
#'   including its name
#' @param repos Data frame of repositories as returned by `repos()` function, with at least a `full_name` column
#' @param commit_message Character string with the commit message. Default automatically generates a message.
#' @param branch Character string specifying the branch name, which must exist already.
#'   Default is NULL (uses default branch).
#' @param create_if_missing Logical indicating whether to create the file if it doesn't exist. Default is TRUE.
#' @param dry_run Logical indicating whether to only simulate the changes without making actual commits.
#'   A dry run reads from GitHub but can't tell whether you are allowed to write. Default is FALSE.
#' @param quiet Logical; if TRUE, suppresses progress and status messages. Default is FALSE.
#'
#' @return
#' Invisibly returns a `data.frame` with class `"file_deploy_result"` containing the following columns:
#'
#' \describe{
#'   \item{repository}{Character, the full repository name (owner/repo)}
#'   \item{status}{Character, indicating the operation result with one of these values:
#'     "created", "updated", "unchanged", "skipped", "error", "would_create", "would_update"}
#'   \item{message}{Character, a description of the action taken or error encountered}
#' }
#'
#' @seealso [`print.file_deploy_result()`] for a formatted summary of deployment results.
#'
#' @export
#'
#' @examplesIf interactive()
#' # Get list of repositories
#' repositories <- repos("my-organization")
#'
#' # See what would change
#' file_deploy(
#'   source_file = "local/path/to/workflow.yml",
#'   target_path = ".github/workflows/ci.yml",
#'   repos = repositories,
#'   dry_run = TRUE
#' )
#'
#' # Deploy a workflow file to all repositories
#' results <- file_deploy(
#'   source_file = "local/path/to/workflow.yml",
#'   target_path = ".github/workflows/ci.yml",
#'   repos = repositories
#' )
#'
#' # Filter to see only successfully updated repositories
#' updated <- results[results$status == "updated", ]
#'
#' # Check for any errors
#' errors <- results[results$status == "error", ]
file_deploy <- function(source_file, target_path, repos,
                        commit_message = NULL, branch = NULL,
                        create_if_missing = TRUE, dry_run = FALSE, quiet = FALSE) {
  check_string(source_file, "source_file")
  check_string(target_path, "target_path")
  check_paths(target_path, "target_path")
  check_repos(repos)
  if (!file.exists(source_file)) {
    cli::cli_abort("Source file does not exist: {.file {source_file}}")
  }
  if (dir.exists(source_file)) {
    cli::cli_abort(c(
      "{.arg source_file} is a directory: {.file {source_file}}",
      i = "To deploy several files, use {.fn file_mapping} with {.fn pr_create}."
    ))
  }

  repositories <- as.character(repos$full_name)
  contents <- readBin(source_file, "raw", file.size(source_file))
  sha <- blob_sha(contents)
  if (is.null(commit_message)) {
    commit_message <- sprintf("Update %s via multideploy automated deployment", target_path)
  }

  if (!quiet) {
    cli::cli_h1("File Deployment")
    cli::cli_alert_info("Source: {.file {source_file}}")
    cli::cli_alert_info("Target: {.file {target_path}}")
    cli::cli_alert_info("Repositories: {length(repositories)}")
    if (dry_run) cli::cli_alert_warning("Dry run: nothing will be changed")
  }

  outcomes <- run_batch(repositories, quiet = quiet, function(i) {
    repo <- repositories[i]
    current <- remote_file(repo, target_path, ref = branch)

    if (is.null(current)) {
      check_reachable(repo, branch)
      if (!create_if_missing) {
        return(outcome("skipped", "File doesn't exist and create_if_missing is FALSE"))
      }
      if (dry_run) return(outcome("would_create", "Would create the file"))
    } else {
      if (identical(current$sha, sha)) return(outcome("unchanged", "Already up to date"))
      if (dry_run) return(outcome("would_update", "Would update the file"))
    }

    put_file(repo, target_path, contents, commit_message, branch = branch, sha = current$sha)
    if (is.null(current)) outcome("created", "File created") else outcome("updated", "File updated")
  })

  results <- data.frame(
    repository = repositories,
    status = column(outcomes, "status"),
    message = column(outcomes, "message")
  )
  class(results) <- c("file_deploy_result", class(results))

  if (!quiet) print(results)
  invisible(results)
}

#' Print method for `"file_deploy_result"` objects
#'
#' This method provides a formatted summary of file deployment results,
#' showing counts by status and details for any errors encountered.
#'
#' @param x An object of class `"file_deploy_result"` as returned by `file_deploy()`
#' @param ... Additional arguments passed to other print methods (not used)
#'
#' @return
#' Invisibly returns the original input data frame unchanged.
#'
#' Displays a formatted summary of deployment results to the console.
#'
#' @export
#'
#' @examplesIf interactive()
#' # Get list of repositories
#' repositories <- repos("my-organization")
#'
#' # Deploy files
#' results <- file_deploy("local/file.R", "remote/file.R", repositories)
#'
#' # Print the summary again
#' print(results)
print.file_deploy_result <- function(x, ...) {
  print_results(x, "Deployment Summary")
  invisible(x)
}
