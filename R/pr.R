#' Create a pull request for changes in multiple repositories
#'
#' Applies the same set of files to many repositories and puts the change up for
#' review in each: it creates a branch, commits the files that differ, and opens
#' a pull request. To commit straight to a branch instead, use [file_deploy()].
#'
#' @section Running it again:
#'
#' It is safe to repeat a call, for example after some repositories failed or
#' after you edited a file. In each repository `pr_create()` compares your files
#' with what is there and does only what is left to do:
#'
#' | Files differ | Pull request open | What happens                                       | Status        |
#' |--------------|-------------------|----------------------------------------------------|---------------|
#' | Yes          | No                | Commits the files to the branch and opens one      | `"created"`   |
#' | Yes          | Yes               | Commits the files to the branch it already has     | `"updated"`   |
#' | No           | Yes               | Nothing                                            | `"unchanged"` |
#' | No           | No                | Nothing                                            | `"unchanged"` |
#'
#' Your local files always win. If someone edits one of them on the branch, the
#' next run puts your version back.
#'
#' If GitHub refuses one of the files, the status is `"error"` and no pull request
#' is opened. The files before it stay on the branch, and the next run continues
#' from there. A pull request that was closed without merging is not opened
#' again, unless you change the files or its branch is gone.
#'
#' A merged pull request leaves its branch behind, unless the repository is set to
#' delete such branches. `pr_create()` won't add to one, since that can lead to
#' conflicts, and reports an `"error"` when there is something new to send. Delete
#' the branch, or use a new `branch_name` for each new piece of work.
#'
#' @param repos Data frame of repositories as returned by `repos()`, with at least
#'   columns for `full_name` and `default_branch`. The latter isn't needed when
#'   you set `base_branch`.
#' @param branch_name Character string with the name of the branch to create for the changes.
#'   If the branch is there already, its commits become part of the pull request. It can't
#'   be the branch that the pull request merges into, or a repository's default branch.
#' @param base_branch Character string with the name of the base branch. Default is NULL
#'   (uses each repository's own default branch).
#' @param title Character string with the PR title. Not needed for a dry run.
#' @param body Character string with the PR description, or NULL for none. Not needed for a dry run.
#' @param create_branch Logical indicating whether to create the branch if it doesn't exist. Default is TRUE.
#' @param file_mapping List mapping local file paths to repository paths, as created by `file_mapping()`
#' @param dry_run Logical indicating whether to only simulate the changes. A dry run
#'   reads from GitHub but can't tell whether you are allowed to write. Default is FALSE.
#' @param quiet Logical; if TRUE, suppresses progress and status messages. Default is FALSE.
#'
#' @return
#' Invisibly returns a `data.frame` with class `"pr_create_result"` containing the following columns:
#'
#' \describe{
#'   \item{repository}{Character, the full repository name (owner/repo)}
#'   \item{pr_url}{Character, the URL of the pull request that the message is about, or NA
#'     if there is none}
#'   \item{status}{Character, indicating the operation result: "created", "updated", "unchanged",
#'     "skipped", "error", "would_create", or "would_update"}
#'   \item{message}{Character, a description of the action taken or error encountered}
#' }
#'
#' @seealso [`print.pr_create_result()`] to display the results in a formatted way.
#'
#' @export
#'
#' @examplesIf interactive()
#' # Get repositories and create file mapping
#' repositories <- repos("my-organization")
#' mapping <- file_mapping(
#'   "local/path/file1.R" = ".github/workflows/ci.yml",
#'   "local/path/file2.R" = "R/utils.R"
#' )
#'
#' # Simulate without making actual changes
#' pr_create(
#'   repos = repositories,
#'   branch_name = "feature-branch",
#'   file_mapping = mapping,
#'   dry_run = TRUE
#' )
#'
#' # Create pull requests in all repositories
#' results <- pr_create(
#'   repos = repositories,
#'   branch_name = "feature-branch",
#'   title = "Update CI workflow",
#'   body = "Standardizing CI workflow across repositories",
#'   file_mapping = mapping
#' )
#'
#' # Only create PRs in repositories where the branch already exists
#' existing_branch_results <- pr_create(
#'   repos = repositories,
#'   branch_name = "existing-branch",
#'   title = "Fix existing branch",
#'   body = "Apply fixes to existing branch",
#'   file_mapping = mapping,
#'   create_branch = FALSE
#' )
pr_create <- function(repos, branch_name, base_branch = NULL,
                      title, body, create_branch = TRUE,
                      file_mapping, dry_run = FALSE, quiet = FALSE) {
  check_string(branch_name, "branch_name")
  if (!is.null(base_branch)) check_string(base_branch, "base_branch")
  if (!dry_run) {
    check_string(title, "title")
    if (!is.null(body)) check_string(body, "body", empty = TRUE)
  }
  check_repos(repos, c("full_name", if (is.null(base_branch)) "default_branch"))
  check_mapping(file_mapping)

  repositories <- as.character(repos$full_name)
  bases <- if (is.null(base_branch)) {
    as.character(repos$default_branch)
  } else {
    rep(base_branch, length(repositories))
  }
  found <- file.exists(names(file_mapping))
  files <- read_files(file_mapping[found])
  left_out <- names(file_mapping)[!found]

  if (!quiet) {
    cli::cli_h1("Pull Request Creation")
    cli::cli_alert_info("Branch name: {.val {branch_name}}")
    cli::cli_alert_info("Files: {length(files)}")
    cli::cli_alert_info("Repositories: {length(repositories)}")
    if (length(left_out) > 0) {
      cli::cli_alert_warning("Left out, because {?it doesn't/they don't} exist: {.file {left_out}}")
    }
    if (dry_run) cli::cli_alert_warning("Dry run: nothing will be changed")
  }

  outcomes <- run_batch(repositories, quiet = quiet, function(i) {
    result <- sync_pull(
      repo = repositories[i],
      branch = branch_name,
      base = bases[i],
      files = files,
      create_branch = create_branch,
      dry_run = dry_run,
      title = title,
      body = body
    )
    if (length(left_out) > 0) {
      result$message <- cli::format_inline("{result$message} (left out: {left_out})")
    }
    result
  })

  results <- data.frame(
    repository = repositories,
    pr_url = column(outcomes, "pr_url"),
    status = column(outcomes, "status"),
    message = column(outcomes, "message")
  )
  class(results) <- c("pr_create_result", class(results))

  if (!quiet) print(results)
  invisible(results)
}

# Read each mapped file once, up front, along with the hash git would give it
read_files <- function(mapping) {
  lapply(seq_along(mapping), function(i) {
    source <- names(mapping)[i]
    raw <- readBin(source, "raw", file.size(source))
    list(path = mapping[[i]], raw = raw, sha = blob_sha(raw))
  })
}

# The files that differ from those on a branch, with the hash each one replaces
changed_files <- function(repo, files, branch) {
  changed <- lapply(files, function(file) {
    file$replaces <- remote_file(repo, file$path, ref = branch)$sha
    if (!identical(file$replaces, file$sha)) file
  })
  Filter(Negate(is.null), changed)
}

# Do whatever is left to do in one repository. All reading comes before the
# first write, so a repository that can't be read is never left half done.
sync_pull <- function(repo, branch, base, files, create_branch, dry_run, title, body) {
  if (identical(branch, base)) {
    cli::cli_abort("{.arg branch_name} is {.val {base}}, which the pull request would merge into.")
  }
  base_sha <- find_branch(repo, base)
  head_sha <- branch_sha(repo, branch)
  has_branch <- !is.null(head_sha)
  if (!has_branch && !create_branch) {
    return(outcome("skipped", "Branch doesn't exist and create_branch is FALSE"))
  }

  # Ask GitHub, because `repos` can be out of date or leave the default branch out
  if (has_branch && identical(branch, gh_fresh("GET /repos/{repo}", repo = repo)$default_branch)) {
    cli::cli_abort("{.arg branch_name} is {.val {branch}}, the default branch of this repository.")
  }

  pulls <- if (has_branch) pulls_from(repo, branch, base)
  open <- Find(function(pull) pull$state == "open", pulls)

  if (is.null(open)) {
    changed <- changed_files(repo, files, base)
    if (length(changed) == 0) {
      return(outcome("unchanged", paste("Every file already matches", base)))
    }

    # Unless GitHub deletes it, a branch outlives its merged pull request. After
    # a squash merge, new commits on it would conflict with the base.
    merged <- Find(
      function(pull) !is.null(pull$merged_at) && identical(pull$head$sha, head_sha),
      pulls
    )
    if (!is.null(merged)) {
      return(outcome("error", sprintf(
        "The branch \"%s\" is left over from a merged pull request. Delete it, or choose another `branch_name`.",
        branch
      ), merged$html_url))
    }
  }

  if (has_branch) changed <- changed_files(repo, files, branch)
  n <- length(changed)
  if (n == 0 && !is.null(open)) {
    return(outcome("unchanged", "The open pull request is up to date", open$html_url))
  }
  if (n == 0 && length(pulls) > 0 && is.null(pulls[[1]]$merged_at)) {
    return(outcome("unchanged", "The pull request was closed without merging", pulls[[1]]$html_url))
  }

  what <- if (!is.null(open)) {
    cli::pluralize("{n} file{?s} in the open pull request")
  } else if (!has_branch) {
    cli::pluralize("a pull request with {n} file{?s}")
  } else if (n > 0) {
    cli::pluralize("a pull request from the existing branch, after committing {n} file{?s} to it")
  } else {
    # An earlier run got as far as the files, but not to the pull request
    "a pull request from the existing branch"
  }

  if (dry_run) {
    if (n > 0) what <- paste0(what, ": ", toString(vapply(changed, function(file) file$path, "")))
    if (is.null(open)) return(outcome("would_create", paste("Would create", what)))
    return(outcome("would_update", paste("Would update", what), open$html_url))
  }

  if (!has_branch) add_branch(repo, branch, from = base_sha)
  problem <- write_files(repo, changed, branch)
  if (!is.null(problem)) return(outcome("error", problem, open$html_url))
  if (!is.null(open)) return(outcome("updated", paste("Updated", what), open$html_url))

  pull <- tryCatch(
    gh_fresh(
      "POST /repos/{repo}/pulls",
      repo = repo, title = title, body = body, head = branch, base = base
    ),
    error = function(e) cli::cli_abort("Could not open the pull request: {error_text(e)}")
  )
  outcome("created", paste("Created", what), pull$html_url)
}

# Commit files to a branch one by one. Returns NULL, or a text that says which
# file GitHub refused. Those before it stay on the branch, so it counts them.
write_files <- function(repo, files, branch) {
  for (i in seq_along(files)) {
    file <- files[[i]]
    verb <- if (is.null(file$replaces)) "Add" else "Update"
    problem <- tryCatch(
      {
        put_file(repo, file$path, file$raw, paste(verb, file$path), branch = branch, sha = file$replaces)
        NULL
      },
      error = error_text
    )
    if (!is.null(problem)) {
      before <- if (i > 1) sprintf("Wrote %d of %d files, then could", i - 1, length(files)) else "Could"
      return(sprintf("%s not write %s: %s", before, file$path, problem))
    }
  }
}

#' Print method for pr_create_result objects
#'
#' This method provides a formatted summary of pull request creation results,
#' showing counts by status, the pull requests, and any errors encountered.
#'
#' @param x An object of class "pr_create_result" as returned by `pr_create()`
#' @param ... Additional arguments passed to other print methods (not used)
#'
#' @return
#' Invisibly returns the original input data frame (x) unchanged, allowing for
#' chained operations. The function's primary purpose is displaying a formatted
#' summary to the console, including:
#'   - Counts of repositories by status
#'   - The pull requests, with clickable URLs
#'   - Details about any errors encountered during the process
#'
#' @export
#'
#' @examplesIf interactive()
#' # Create PRs
#' results <- pr_create(
#'   repos = repos("my-organization"),
#'   branch_name = "feature-branch",
#'   title = "Update configuration",
#'   body = "Standardize configuration across repos",
#'   file_mapping = file_mapping("config.yml" = ".github/config.yml")
#' )
#'
#' print(results)  # Print the summary again
print.pr_create_result <- function(x, ...) {
  print_results(x, "Pull Request Summary")
  invisible(x)
}
