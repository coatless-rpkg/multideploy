#' List repositories for a user or organization
#'
#' Lists the repositories that belong to a GitHub account, one row each. The
#' result is what [file_deploy()] and [pr_create()] expect as `repos`, and you
#' can filter it like any other data frame first.
#'
#' @section Which repositories are listed:
#'
#' It depends on whose account it is and on what your token can see.
#'
#' | `type`                | An organization              | Your own account                         | Someone else       |
#' |-----------------------|------------------------------|------------------------------------------|--------------------|
#' | `"owner"` (default)   | All of its repositories      | All that you own                         | Public ones        |
#' | `"public"`            | Its public ones              | Public ones that you own                 | Public ones        |
#' | `"private"`           | Its private ones             | Private ones that you own                | None               |
#' | `"member"`            | Those you are a member of    | Those you collaborate on                 | As GitHub decides  |
#' | `"all"`               | Same as `"owner"`            | Those you own or collaborate on          | As GitHub decides  |
#'
#' Private repositories appear only if your token can see them. Repositories
#' that belong to your organizations are never part of your own account's list.
#' Call `repos()` with the organization's name for those.
#'
#' @param owner Character string specifying the GitHub username or organization name
#' @param type Character string specifying the type of repositories to list:
#'   `"all"`, `"owner"`, `"public"`, `"private"`, or `"member"`. Default is `"owner"`.
#' @param per_page Number of repositories to request at a time, at most 100. Default is 100.
#' @param max_pages Maximum number of requests to make. Default is 10, which is
#'   enough for 1,000 repositories. You are told when there may be more.
#' @param filter_regex Optional regular expression to filter repositories by name
#' @param quiet Logical; if TRUE, suppresses progress and status messages. Default is FALSE.
#'
#' @return
#' Returns a `data.frame` of repositories with the following columns:
#'
#' \describe{
#'   \item{name}{Character, repository name without owner prefix}
#'   \item{full_name}{Character, complete repository identifier (owner/repo)}
#'   \item{default_branch}{Character, the name of the default branch (e.g., "main" or "master")}
#'   \item{private}{Logical, TRUE if repository is private, FALSE if public}
#' }
#'
#' @export
#'
#' @examplesIf interactive()
#' # Get all repositories that belong to an organization
#' org_repos <- repos("orgname")
#'
#' # Get only its public repositories
#' org_public_repos <- repos("orgname", type = "public")
#'
#' # Filter repositories by name pattern
#' api_repos <- repos("orgname", filter_regex = "^api-")
#'
#' # Look at no more than 100 repositories
#' some_repos <- repos("large-org", per_page = 50, max_pages = 2)
repos <- function(owner, type = "owner", per_page = 100,
                  max_pages = 10, filter_regex = NULL, quiet = FALSE) {
  types <- c("owner", "all", "public", "private", "member")
  if (!is.character(type) || length(type) != 1 || !type %in% types) {
    cli::cli_abort("{.arg type} must be one of {.or {.val {types}}}.")
  }

  items <- do.call(gh_list, c(
    repos_request(owner, type),
    list(per_page = per_page, max_pages = max_pages, quiet = quiet)
  ))
  found <- data.frame(
    name = vapply(items, function(x) x$name, ""),
    full_name = vapply(items, function(x) x$full_name, ""),
    default_branch = vapply(items, function(x) x$default_branch, ""),
    private = vapply(items, function(x) x$private, NA)
  )

  # Someone else's private repositories can't be asked for, only left out
  if (type %in% c("public", "private")) {
    found <- found[found$private == (type == "private"), ]
  }

  if (is.null(filter_regex)) {
    if (!quiet) cli::cli_alert_info("Found {nrow(found)} repositor{?y/ies} for {.val {owner}}")
  } else {
    total <- nrow(found)
    found <- found[grepl(filter_regex, found$name), ]
    if (!quiet) {
      cli::cli_alert_info(
        "{nrow(found)} of {total} repositor{?y/ies} for {.val {owner}} match {.val {filter_regex}}"
      )
    }
  }

  row.names(found) <- NULL
  found
}

# Only the endpoints for organizations and for yourself include private
# repositories, so the one to ask depends on whose account it is
repos_request <- function(owner, type) {
  account <- gh_fresh("GET /users/{username}", username = owner)
  if (identical(account$type, "Organization")) {
    return(list(
      "GET /orgs/{org}/repos",
      org = owner,
      type = if (type == "owner") "all" else type,
      # The other two endpoints do this by themselves, but here the newest come first
      sort = "full_name"
    ))
  }

  signed_out <- function(e) NULL
  me <- tryCatch(
    gh_fresh("GET /user")$login,
    http_error_401 = signed_out, http_error_403 = signed_out
  )
  if (identical(account$login, me)) {
    # Not `type`: on this endpoint that adds the repositories of every
    # organization you belong to
    return(list(
      "GET /user/repos",
      affiliation = switch(type, member = "collaborator", all = "owner,collaborator", "owner"),
      visibility = if (type %in% c("public", "private")) type else "all"
    ))
  }

  list(
    "GET /users/{username}/repos",
    username = owner,
    type = if (type %in% c("all", "member")) type else "owner"
  )
}
