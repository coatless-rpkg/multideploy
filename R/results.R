# file_deploy() and pr_create() both work through a list of repositories and
# report one row for each. This file holds the parts they share.

# What happened in one repository
outcome <- function(status, message, pr_url = NULL) {
  list(status = status, message = message, pr_url = if (is.null(pr_url)) NA_character_ else pr_url)
}

# Call `f` for each repository in turn and collect the outcomes. An error in one
# becomes its outcome, and the rest still get their turn.
run_batch <- function(repos, f, quiet) {
  if (!quiet) cli::cli_progress_bar("Processing repositories", total = length(repos))
  outcomes <- vector("list", length(repos))
  for (i in seq_along(repos)) {
    outcomes[[i]] <- tryCatch(f(i), error = function(e) outcome("error", error_text(e)))
    if (!quiet) {
      show_status(outcomes[[i]]$status, c(paste0(repos[i], ":"), outcomes[[i]]$message))
      cli::cli_progress_update()
    }
  }
  outcomes
}

# One column of the results from run_batch()
column <- function(outcomes, name) {
  vapply(outcomes, function(x) x[[name]], "")
}

statuses <- c(
  "created", "updated", "would_create", "would_update", "unchanged", "skipped", "error"
)

# A text with the symbol that goes with a status. It is passed as a value, so
# braces in it are printed rather than evaluated.
show_status <- function(status, text) {
  text <- paste(text, collapse = " ")
  symbol <- switch(status,
    created = , updated = "v",
    would_create = , would_update = ">",
    skipped = "!",
    error = "x",
    "i"
  )
  cli::cli_bullets(structure("{text}", names = symbol))
}

# The body of both print methods. A result with columns removed is still a data
# frame, so it is printed as one.
print_results <- function(x, title) {
  if (!all(c("repository", "status", "message") %in% names(x))) {
    class(x) <- "data.frame"
    return(print(x))
  }

  cli::cli_h2(title)
  if (nrow(x) == 0) cli::cli_alert_info("No repositories")
  for (status in intersect(statuses, x$status)) {
    count <- sum(x$status == status)
    show_status(status, cli::pluralize("{status}: {count} repositor{?y/ies}"))
  }

  if (!is.null(x$pr_url) && any(!is.na(x$pr_url))) {
    cli::cli_h3("Pull Requests")
    for (i in which(!is.na(x$pr_url))) {
      cli::cli_bullets(c("*" = "{x$repository[i]}: {.url {x$pr_url[i]}}"))
    }
  }

  if (any(x$status == "error")) {
    cli::cli_h3("Error Details")
    for (i in which(x$status == "error")) {
      show_status("error", c(paste0(x$repository[i], ":"), x$message[i]))
    }
  }
}
