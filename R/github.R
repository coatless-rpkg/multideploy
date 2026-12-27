# Everything multideploy asks of GitHub goes through this file. These functions
# signal errors. Turning an error into a message or a result row is the job of
# the functions that call them.

# gh keeps GET responses on disk, and GitHub marks them as fresh for a minute.
# A second run within that minute would see files as they were before the first
# one changed them, so the cache stays off.
gh_fresh <- function(endpoint, ...) {
  old <- options(gh_cache = FALSE)
  on.exit(options(old))
  gh::gh(endpoint, ...)
}

# The items from an endpoint that returns a list. GitHub caps a page at 100.
gh_list <- function(endpoint, ..., per_page, max_pages, quiet) {
  per_page <- min(per_page, 100)
  limit <- per_page * max_pages
  items <- gh_fresh(
    endpoint, ...,
    per_page = per_page, .limit = limit, .progress = !quiet && interactive()
  )

  if (!quiet && length(items) >= limit) {
    cli::cli_alert_warning(
      "Stopped at {limit}, the most {.code max_pages = {max_pages}} allows. There may be more."
    )
  }
  items
}

# gh puts a path into the URL as it is, where `#`, `?`, and `%` mean something
# else. `repeated` makes sure that a file named "a%20b" isn't taken for "a b".
url_path <- function(x) {
  escaped <- utils::URLencode(enc2utf8(x), reserved = TRUE, repeated = TRUE)
  gsub("%2F", "/", escaped, fixed = TRUE)
}

# The hash git gives a file with these contents. Comparing hashes tells whether
# a file changed without downloading it, whatever its size or type.
blob_sha <- function(raw) {
  cli::hash_raw_sha1(c(charToRaw(paste("blob", length(raw))), as.raw(0), raw))
}

# A file's details, or NULL if GitHub doesn't have it. GitHub gives the same
# answer for a file, a branch, and a repository it can't find, so follow a NULL
# with check_reachable() before treating the file as missing. Files above 1 MB
# can only be asked for with this media type.
remote_file <- function(repo, path, ref = NULL) {
  file <- tryCatch(
    gh_fresh(
      "GET /repos/{repo}/contents/{path}",
      repo = repo, path = url_path(path), ref = ref,
      .accept = "application/vnd.github.object+json"
    ),
    http_error_404 = function(e) NULL
  )
  if (!is.null(file) && !identical(file$type, "file")) {
    kind <- if (identical(file$type, "dir")) "directory" else file$type
    cli::cli_abort("{.file {path}} is a {kind} on GitHub, not a file.")
  }
  file
}

check_reachable <- function(repo, branch = NULL) {
  if (!is.null(branch)) {
    find_branch(repo, branch)
  } else {
    tryCatch(
      gh_fresh("GET /repos/{repo}", repo = repo),
      http_error_404 = function(e) {
        cli::cli_abort("Can't find the repository. Check its name, and that your token can see it.")
      }
    )
  }
}

# The bytes of a file found by remote_file(). GitHub leaves them out above 1 MB.
remote_raw <- function(repo, file) {
  if (identical(file$encoding, "none")) {
    file <- gh_fresh("GET /repos/{repo}/git/blobs/{sha}", repo = repo, sha = file$sha)
  }
  base64enc::base64decode(gsub("\n", "", file$content))
}

put_file <- function(repo, path, raw, message, branch = NULL, sha = NULL) {
  gh_fresh(
    "PUT /repos/{repo}/contents/{path}",
    repo = repo, path = url_path(path), message = message,
    content = if (length(raw) > 0) base64enc::base64encode(raw) else "",
    branch = branch, sha = sha
  )
}

# The latest commit on a branch, or NULL if GitHub doesn't have the branch
branch_sha <- function(repo, branch) {
  tryCatch(
    gh_fresh("GET /repos/{repo}/git/ref/heads/{branch}", repo = repo, branch = url_path(branch))$object$sha,
    http_error_404 = function(e) NULL
  )
}

# The same for a branch that has to be there
find_branch <- function(repo, branch) {
  sha <- branch_sha(repo, branch)
  if (is.null(sha)) {
    cli::cli_abort(
      "Can't find the branch {.val {branch}}. Check its name, and that your token can see the repository."
    )
  }
  sha
}

add_branch <- function(repo, branch, from) {
  gh_fresh("POST /repos/{repo}/git/refs", repo = repo, ref = paste0("refs/heads/", branch), sha = from)
}

# Pull requests from `branch` into `base`, open or not, newest first
pulls_from <- function(repo, branch, base) {
  gh_fresh(
    "GET /repos/{repo}/pulls",
    repo = repo, state = "all", base = base, per_page = 100,
    head = paste0(sub("/.*", "", repo), ":", branch)
  )
}

# An error as one line, in GitHub's own words when they come from GitHub
error_text <- function(e) {
  one_line <- function(text) gsub("\\s*\n\\s*", " ", trimws(text))
  body <- e$response_content
  if (is.null(body$message)) {
    return(one_line(cli::ansi_strip(conditionMessage(e))))
  }

  # Some errors have a message of their own, others only name a field and a code
  details <- lapply(body$errors, function(x) {
    if (!is.list(x)) return(x)
    if (is.null(x$message)) paste(c(x$field, x$code), collapse = " ") else x$message
  })
  text <- one_line(paste(c(body$message, unlist(details)), collapse = ": "))
  status <- sub("http_error_", "", grep("^http_error_", class(e), value = TRUE))
  sprintf("%s (HTTP %s)", sub("\\.$", "", text), status)
}
