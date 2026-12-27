# file_content() -------------------------------------------------------------

test_that("file_content() returns the text and its sha", {
  local_github(repos = list("octocat/app" = list(
    files = list("a.txt" = "caf\u00e9\n"),
    branches = list(dev = list("a.txt" = "dev\n"))
  )))

  expect_equal(
    file_content("octocat/app", "a.txt"),
    list(content = "caf\u00e9\n", sha = blob_sha(charToRaw("caf\u00e9\n")))
  )
  expect_equal(file_content("octocat/app", "a.txt", ref = "dev")$content, "dev\n")
})

test_that("file_content() returns the whole file above GitHub's 1 MB limit", {
  large <- strrep("0123456789", 150000)
  local_github(repos = list("octocat/app" = list(files = list("large.txt" = large))))
  expect_identical(file_content("octocat/app", "large.txt")$content, large)
})

test_that("file_content() returns NULL and says why, unless quiet", {
  github <- local_github(repos = list("octocat/app" = list(files = list("logo.png" = as.raw(c(1, 0, 2))))))

  expect_message(expect_null(file_content("octocat/app", "nope.txt")), "Not found")
  expect_message(expect_null(file_content("octocat/app", "logo.png")), "binary")
  expect_no_message(expect_null(file_content("octocat/app", "nope.txt", quiet = TRUE)))

  github$fail("nope.txt", 401, "Bad credentials")
  expect_message(expect_null(file_content("octocat/app", "nope.txt")), "Bad credentials \\(HTTP 401\\)")
})

# file_update() --------------------------------------------------------------

test_that("file_update() creates a file, then replaces it given its sha", {
  github <- local_github(repos = list("octocat/app" = list(branches = list(dev = list()))))

  expect_message(
    created <- file_update("octocat/app", "a.txt", "one", "Add a.txt", branch = "dev"),
    "Created file"
  )
  expect_type(created$commit$sha, "character")
  expect_message(
    file_update("octocat/app", "a.txt", "two", "Update a.txt", branch = "dev", sha = created$content$sha),
    "Updated file"
  )
  expect_equal(github$file("octocat/app", "a.txt", "dev"), charToRaw("two"))
  expect_null(github$file("octocat/app", "a.txt", "main"))
})

test_that("file_update() returns NULL when GitHub refuses, and says so even when quiet", {
  local_github(repos = list("octocat/app" = list(read_only = TRUE)))
  expect_message(
    expect_null(file_update("octocat/app", "a.txt", "one", "Add a.txt", quiet = TRUE)),
    "Resource not accessible"
  )
})

test_that("file_update() refuses a vector of lines rather than sending the first", {
  github <- local_github(repos = list("octocat/app" = list()))
  expect_error(file_update("octocat/app", "a.txt", c("one", "two"), "Add a.txt"), "single string")
  expect_length(github$writes(), 0)
})

test_that("file_update() refuses a path that isn't one of a file", {
  github <- local_github(repos = list("octocat/app" = list()))
  for (path in list("docs/", "/a.txt", "docs\\a.txt", "", c("a.txt", "b.txt"))) {
    expect_error(file_update("octocat/app", path, "one", "Add it"), "path")
  }
  expect_length(github$requests(), 0)
})

# file_deploy() --------------------------------------------------------------

test_that("each repository is created, updated, or left alone as needed", {
  github <- local_github(repos = list(
    "octocat/new" = list(),
    "octocat/old" = list(files = list("ci.yml" = "old\n")),
    "octocat/same" = list(files = list("ci.yml" = "new\n"))
  ))
  repos <- repo_table("octocat/new", "octocat/old", "octocat/same")

  result <- file_deploy(local_source("new\n"), "ci.yml", repos, quiet = TRUE)

  expect_s3_class(result, c("file_deploy_result", "data.frame"), exact = TRUE)
  expect_named(result, c("repository", "status", "message"))
  expect_equal(result$repository, repos$full_name)
  expect_equal(result$status, c("created", "updated", "unchanged"))
  expect_length(github$writes(), 2)
  for (repo in repos$full_name) expect_equal(github$file(repo, "ci.yml"), charToRaw("new\n"))
})

test_that("running the same deployment again changes nothing", {
  github <- local_github(repos = list("octocat/app" = list()))
  deploy <- function() file_deploy(local_source("x"), "a.txt", repo_table("octocat/app"), quiet = TRUE)$status

  expect_equal(deploy(), "created")
  expect_equal(deploy(), "unchanged")
  expect_length(github$writes(), 1)
})

test_that("a dry run reports the same decisions and writes nothing", {
  github <- local_github(repos = list(
    "octocat/new" = list(),
    "octocat/old" = list(files = list("ci.yml" = "old"))
  ))

  result <- file_deploy(
    local_source("new"), "ci.yml", repo_table("octocat/new", "octocat/old", "octocat/typo"),
    dry_run = TRUE, quiet = TRUE
  )

  expect_equal(result$status, c("would_create", "would_update", "error"))
  expect_match(result$message[1:2], "^Would ")
  expect_match(result$message[3], "repository")
  expect_length(github$writes(), 0)
})

test_that("a rejected write is an error in GitHub's words and doesn't stop the rest", {
  local_github(repos = list(
    "octocat/archived" = list(archived = TRUE),
    "octocat/app" = list()
  ))

  result <- file_deploy(
    local_source("x"), "a.txt", repo_table("octocat/archived", "octocat/app"),
    quiet = TRUE
  )

  expect_equal(result$status, c("error", "created"))
  expect_equal(result$message[1], "Repository was archived so is read-only (HTTP 403)")
})

test_that("a rejected token is an error, not a missing file", {
  github <- local_github(repos = list("octocat/app" = list()))
  github$fail("contents", 401, "Bad credentials")

  result <- file_deploy(local_source("x"), "a.txt", repo_table("octocat/app"), dry_run = TRUE, quiet = TRUE)

  expect_equal(result$status, "error")
  expect_equal(result$message, "Bad credentials (HTTP 401)")
})

test_that("a branch can be chosen, and one that doesn't exist is an error", {
  github <- local_github(repos = list("octocat/app" = list(branches = list(dev = list()))))
  deploy <- function(...) {
    file_deploy(local_source("x"), "a.txt", repo_table("octocat/app"), ..., quiet = TRUE)
  }

  expect_equal(deploy(branch = "dev")$status, "created")
  expect_equal(github$file("octocat/app", "a.txt", "dev"), charToRaw("x"))
  expect_null(github$file("octocat/app", "a.txt", "main"))

  missing <- deploy(branch = "nope", dry_run = TRUE)
  expect_equal(missing$status, "error")
  expect_match(missing$message, "nope")
})

test_that("create_if_missing = FALSE only updates", {
  local_github(repos = list("octocat/new" = list(), "octocat/old" = list(files = list("a.txt" = "old"))))
  result <- file_deploy(
    local_source("x"), "a.txt", repo_table("octocat/new", "octocat/old"),
    create_if_missing = FALSE, quiet = TRUE
  )
  expect_equal(result$status, c("skipped", "updated"))
})

test_that("files arrive byte for byte", {
  github <- local_github(repos = list("octocat/app" = list()))
  for (bytes in list(raw(0), as.raw(c(1, 0, 255, 0)), charToRaw("a\r\nb\r\n"), rep(as.raw(1:4), 400000))) {
    source <- local_source(bytes)
    expect_no_error(result <- file_deploy(source, "file", repo_table("octocat/app"), quiet = TRUE))
    expect_true(result$status %in% c("created", "updated"))
    expect_identical(github$file("octocat/app", "file"), bytes)
    expect_equal(file_deploy(source, "file", repo_table("octocat/app"), quiet = TRUE)$status, "unchanged")
  }
})

test_that("the commit message can be set and has a default", {
  messages <- character()
  github <- local_github(repos = list("octocat/app" = list()))
  httr2::local_mocked_responses(function(req) {
    messages <<- c(messages, req$body$data$message)
    github$respond(req)
  })

  file_deploy(local_source("1"), "a.txt", repo_table("octocat/app"), quiet = TRUE)
  file_deploy(local_source("2"), "a.txt", repo_table("octocat/app"), commit_message = "Mine", quiet = TRUE)

  expect_equal(messages, c("Update a.txt via multideploy automated deployment", "Mine"))
})

test_that("no repositories is an empty result, not a crash", {
  local_github()
  result <- file_deploy(local_source("x"), "a.txt", repo_table(), quiet = TRUE)
  expect_equal(nrow(result), 0)
  expect_named(result, c("repository", "status", "message"))
  expect_notice(file_deploy(local_source("x"), "a.txt", repo_table()), "No repositories")
})

test_that("bad input stops before any request", {
  github <- local_github(repos = list("octocat/app" = list()))

  expect_error(file_deploy("nope.txt", "a.txt", repo_table("octocat/app")), "does not exist")
  expect_error(file_deploy(tempdir(), "a.txt", repo_table("octocat/app")), "directory")
  expect_error(file_deploy(local_source("x"), "a.txt", "octocat/app"), "full_name")
  for (path in c(".github/workflows/", "/a.txt", ".github\\a.txt", "")) {
    expect_error(file_deploy(local_source("x"), path, repo_table("octocat/app")), "target_path")
  }
  expect_length(github$requests(), 0)
})

test_that("quiet = TRUE prints nothing and otherwise the summary comes once", {
  local_github(repos = list("octocat/app" = list()))
  source <- local_source("x")

  expect_silent(file_deploy(source, "a.txt", repo_table("octocat/app"), quiet = TRUE))

  shown <- cli::cli_fmt(visible <- withVisible(file_deploy(source, "a.txt", repo_table("octocat/app")))$visible)
  expect_equal(sum(grepl("Deployment Summary", shown)), 1)
  expect_false(visible)
})

test_that("the console output reads well", {
  local_github(repos = list(
    "octocat/new" = list(),
    "octocat/old" = list(files = list("ci.yml" = "old")),
    "octocat/same" = list(files = list("ci.yml" = "x")),
    "octocat/archived" = list(archived = TRUE)
  ))
  repos <- repo_table("octocat/new", "octocat/old", "octocat/same", "octocat/archived")
  withr::local_dir(withr::local_tempdir())
  writeBin(charToRaw("x"), "ci.yml")

  expect_snapshot(file_deploy("ci.yml", ".github/ci.yml", repos[1, ], dry_run = TRUE))
  expect_snapshot(file_deploy("ci.yml", "ci.yml", repos))
})
