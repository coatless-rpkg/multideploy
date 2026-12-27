source(system.file("fake-github.R", package = "multideploy"), local = TRUE)

# Send every request to a pretend GitHub until the calling test ends
local_github <- function(..., env = parent.frame()) {
  github <- fake_github(...)
  httr2::local_mocked_responses(github$respond, env = env)
  withr::local_envvar(
    GITHUB_PAT = paste0("ghp_", strrep("0", 36)),
    GITHUB_API_URL = NA,
    .local_envir = env
  )
  github
}

# A temporary file holding exactly these bytes
local_source <- function(content, env = parent.frame()) {
  path <- withr::local_tempfile(.local_envir = env)
  writeBin(if (is.raw(content)) content else charToRaw(content), path)
  path
}

# Repositories as repos() returns them
repo_table <- function(...) {
  data.frame(full_name = c(character(), ...), default_branch = rep("main", ...length()))
}

# A mapping to these paths from temporary files that hold this text
local_mapping <- function(..., env = parent.frame()) {
  contents <- list(...)
  sources <- vapply(contents, local_source, "", env = env)
  stats::setNames(as.list(names(contents)), sources)
}

# expect_message() and expect_no_message() for functions that say more than one
# thing. The usual ones let the other messages through to the console.
expect_notice <- function(object, regexp) {
  suppressMessages(expect_message(object, gsub(" ", "\\\\s+", regexp)))
}
expect_no_notice <- function(object, regexp) {
  suppressMessages(expect_no_message(object, message = regexp))
}
