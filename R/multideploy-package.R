#' @details
#' Most rollouts take three steps:
#'
#' 1. List the repositories with [repos()], then filter them like any other data frame.
#' 2. Say which local file goes where with [file_mapping()].
#' 3. Open a pull request in each repository with [pr_create()]. To commit a
#'    single file straight to a branch instead, use [file_deploy()].
#'
#' Both of the last two take `dry_run = TRUE` to show what they would do first.
#' To read or write one file in one repository, use [file_content()] and
#' [file_update()].
#'
#' @keywords internal
"_PACKAGE"

## usethis namespace: start
## usethis namespace: end
NULL
