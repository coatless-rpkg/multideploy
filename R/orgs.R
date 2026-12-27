#' List organizations for the authenticated user
#'
#' Lists the organizations that you belong to, as far as your token can see them.
#' A classic token needs the `read:org` or `user` scope for this. GitHub doesn't
#' tell fine-grained tokens which organizations you belong to, so with one of
#' those the list is empty. [repos()] works with either, given a name.
#'
#' @param per_page Number of organizations to request at a time, at most 100. Default is 100.
#' @param max_pages Maximum number of requests to make. Default is 5. You are
#'   told when there may be more.
#' @param quiet Logical; if TRUE, suppresses progress and status messages. Default is FALSE.
#'
#' @return
#' Returns a `data.frame` of organizations with the following columns:
#'
#' \describe{
#'   \item{login}{Character, the organization's username/login name}
#'   \item{url}{Character, the API URL for the organization}
#' }
#'
#' The `data.frame` is ordered as returned by the GitHub API (typically alphabetically).
#'
#' @export
#'
#' @examplesIf interactive()
#' # Get all organizations for the authenticated user
#' my_orgs <- orgs()
#'
#' # Retrieve silently without progress messages
#' my_orgs <- orgs(quiet = TRUE)
#'
#' # Extract just the organization names
#' org_names <- orgs()$login
orgs <- function(per_page = 100, max_pages = 5, quiet = FALSE) {
  items <- gh_list("GET /user/orgs", per_page = per_page, max_pages = max_pages, quiet = quiet)
  found <- data.frame(
    login = vapply(items, function(x) x$login, ""),
    url = vapply(items, function(x) x$url, "")
  )
  if (!quiet) {
    cli::cli_alert_info("Found {nrow(found)} organization{?s} for the authenticated user")
  }
  found
}
