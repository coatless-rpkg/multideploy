test_that("blob_sha() matches `git hash-object`", {
  expect_equal(blob_sha(charToRaw("hello\n")), "ce013625030ba8dba906f756967f9e9ca394464a")
  expect_equal(blob_sha(raw(0)), "e69de29bb2d1d6434b8b29ae775ad8c2e48c5391")
})

test_that("url_path() escapes a path but keeps the slashes", {
  expect_equal(url_path(".github/workflows/ci.yml"), ".github/workflows/ci.yml")
  expect_equal(url_path("a b/C#.md"), "a%20b/C%23.md")
  expect_equal(url_path("docs/"), "docs/")
})

test_that("url_path() escapes a name that looks escaped already", {
  expect_equal(url_path("Annual%20Report.md"), "Annual%2520Report.md")
  expect_equal(url_path("a%2Fb/c d.md"), "a%252Fb/c%20d.md")
})

test_that("gh's cache is off during a request and back as it was afterwards", {
  local_github()
  withr::local_options(gh_cache = TRUE)
  during <- NULL
  httr2::local_mocked_responses(function(req) {
    during <<- getOption("gh_cache")
    httr2::response_json(body = list(login = "octocat"))
  })

  gh_fresh("GET /user")

  expect_false(during)
  expect_true(getOption("gh_cache"))
})

test_that("remote_file() is NULL only when GitHub says the file isn't there", {
  github <- local_github(repos = list("octocat/app" = list(files = list("a.txt" = "hello\n"))))

  expect_equal(remote_file("octocat/app", "a.txt")$sha, "ce013625030ba8dba906f756967f9e9ca394464a")
  expect_null(remote_file("octocat/app", "b.txt"))

  github$fail("contents/a.txt", 401, "Bad credentials")
  expect_error(remote_file("octocat/app", "a.txt"), class = "http_error_401")
})

test_that("remote_file() refuses a directory", {
  local_github(repos = list("octocat/app" = list(files = list("R/a.R" = "1"))))
  expect_error(remote_file("octocat/app", "R"), "directory")
})

test_that("files with special characters in their path can be read and written", {
  github <- local_github(repos = list("octocat/app" = list(files = list("Annual Report.md" = "keep me"))))

  for (path in c("docs/C# notes.md", "Annual%20Report.md")) {
    put_file("octocat/app", path, charToRaw("hi"), "Add notes")
    expect_equal(github$file("octocat/app", path), charToRaw("hi"))
    expect_equal(remote_file("octocat/app", path)$path, path)
  }
  expect_equal(github$file("octocat/app", "Annual Report.md"), charToRaw("keep me"))
})

test_that("remote_raw() returns the exact bytes, whatever the size", {
  local_github(repos = list("octocat/app" = list(files = list(
    "empty" = raw(0),
    "binary" = as.raw(c(1, 0, 255)),
    "large" = rep(as.raw(1:4), 500000)
  ))))
  bytes <- function(path) remote_raw("octocat/app", remote_file("octocat/app", path))

  expect_equal(bytes("empty"), raw(0))
  expect_equal(bytes("binary"), as.raw(c(1, 0, 255)))
  expect_equal(bytes("large"), rep(as.raw(1:4), 500000))
})

test_that("branch_sha() is NULL for a missing branch and handles slashes", {
  local_github(repos = list("octocat/app" = list(branches = list("fix/a" = list()))))

  expect_type(branch_sha("octocat/app", "main"), "character")
  expect_type(branch_sha("octocat/app", "fix/a"), "character")
  expect_null(branch_sha("octocat/app", "nope"))
})

test_that("error_text() is one line in GitHub's own words", {
  github <- local_github(repos = list(
    "octocat/old" = list(archived = TRUE),
    "octocat/app" = list(branches = list(same = list()))
  ))
  text <- function(expr) tryCatch(expr, error = error_text)

  expect_equal(
    text(put_file("octocat/old", "a.txt", charToRaw("a"), "Add")),
    "Repository was archived so is read-only (HTTP 403)"
  )
  expect_equal(
    text(gh_fresh("POST /repos/{repo}/pulls", repo = "octocat/app", title = "t", head = "same", base = "main")),
    "Validation Failed: No commits between main and same (HTTP 422)"
  )
  expect_equal(text(stop("Something\n  else")), "Something else")
})

test_that("error_text() explains an error that GitHub describes in several lines or in codes", {
  refused <- function(body) {
    error_text(structure(
      class = c("github_error", "http_error_422", "error", "condition"),
      list(message = "GitHub API error (422)", response_content = body)
    ))
  }

  expect_equal(
    refused(list(message = "Repository rule violations found\n\nChanges must be made through a pull request.\n\n")),
    "Repository rule violations found Changes must be made through a pull request (HTTP 422)"
  )
  expect_equal(
    refused(list(message = "Validation Failed", errors = list(
      list(resource = "PullRequest", field = "head", code = "invalid"),
      list(resource = "PullRequest", field = "base", code = "custom", message = "base is gone")
    ))),
    "Validation Failed: head invalid: base is gone (HTTP 422)"
  )
})

test_that("gh_list() follows pages up to the limit", {
  repos <- stats::setNames(rep(list(list()), 150), sprintf("octocat/r%03d", 1:150))
  local_github(repos = repos)
  fetch <- function(...) length(gh_list("GET /user/repos", ..., quiet = TRUE))

  expect_equal(fetch(per_page = 100, max_pages = 10), 150)
  expect_equal(fetch(per_page = 100, max_pages = 1), 100)
  expect_equal(fetch(per_page = 200, max_pages = 10), 150)
  expect_equal(fetch(per_page = 7, max_pages = 3), 21)
})
