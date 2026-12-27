open_pulls <- function(repos, mapping, branch = "update", ...) {
  if (is.character(repos)) repos <- repo_table(repos)
  pr_create(repos, branch, title = "Update files", body = "Details", file_mapping = mapping, ..., quiet = TRUE)
}

test_that("a pull request holds every file that differs, and the base stays as it was", {
  github <- local_github(repos = list(
    "octocat/new" = list(),
    "octocat/old" = list(files = list("a.txt" = "old", "b.txt" = "b"))
  ))

  result <- open_pulls(c("octocat/new", "octocat/old"), local_mapping("a.txt" = "a", "b.txt" = "b"))

  expect_s3_class(result, c("pr_create_result", "data.frame"), exact = TRUE)
  expect_named(result, c("repository", "pr_url", "status", "message"))
  expect_equal(result$status, c("created", "created"))
  expect_equal(result$pr_url, paste0("https://github.com/octocat/", c("new", "old"), "/pull/1"))
  expect_match(result$message, "2 files", all = FALSE)
  expect_match(result$message, "1 file$", all = FALSE)

  pull <- github$pulls("octocat/new")[[1]]
  expect_equal(pull[c("title", "body", "head", "base")],
               list(title = "Update files", body = "Details", head = "update", base = "main"))
  for (repo in c("octocat/new", "octocat/old")) {
    expect_equal(github$file(repo, "a.txt", "update"), charToRaw("a"))
    expect_equal(github$file(repo, "b.txt", "update"), charToRaw("b"))
  }
  expect_null(github$file("octocat/new", "a.txt", "main"))
  expect_equal(github$file("octocat/old", "a.txt", "main"), charToRaw("old"))
  expect_length(grep("^PUT .*octocat/old", github$writes()), 1)
})

test_that("each repository uses its own default branch, unless base_branch is given", {
  github <- local_github(repos = list(
    "octocat/one" = list(branches = list(dev = list())),
    "octocat/two" = list(default_branch = "master", branches = list(dev = list()))
  ))
  repos <- data.frame(full_name = c("octocat/one", "octocat/two"), default_branch = c("main", "master"))
  bases <- function(number) c(github$pulls("octocat/one")[[number]]$base, github$pulls("octocat/two")[[number]]$base)

  open_pulls(repos, local_mapping("a.txt" = "a"))
  expect_equal(bases(1), c("main", "master"))

  open_pulls(repos, local_mapping("a.txt" = "a"), branch = "other", base_branch = "dev")
  expect_equal(bases(2), c("dev", "dev"))
})

test_that("running again leaves an up-to-date pull request alone", {
  github <- local_github(repos = list("octocat/app" = list()))
  mapping <- local_mapping("a.txt" = "a")
  first <- open_pulls("octocat/app", mapping)
  before <- length(github$writes())

  again <- open_pulls("octocat/app", mapping)

  expect_equal(again$status, "unchanged")
  expect_equal(again$pr_url, first$pr_url)
  expect_length(github$writes(), before)
})

test_that("running again with new contents updates the open pull request", {
  github <- local_github(repos = list("octocat/app" = list()))
  first <- open_pulls("octocat/app", local_mapping("a.txt" = "a", "b.txt" = "b"))

  again <- open_pulls("octocat/app", local_mapping("a.txt" = "a2", "b.txt" = "b"))

  expect_equal(again$status, "updated")
  expect_equal(again$pr_url, first$pr_url)
  expect_match(again$message, "1 file ")
  expect_length(github$pulls("octocat/app"), 1)
  expect_equal(github$file("octocat/app", "a.txt", "update"), charToRaw("a2"))
})

test_that("a repository that already matches gets no branch and no pull request", {
  github <- local_github(repos = list("octocat/app" = list(files = list("a.txt" = "a"))))

  result <- open_pulls("octocat/app", local_mapping("a.txt" = "a"))

  expect_equal(result$status, "unchanged")
  expect_equal(result$pr_url, NA_character_)
  expect_match(result$message, "main")
  expect_length(github$writes(), 0)
})

test_that("a dry run makes the same decisions and writes nothing", {
  github <- local_github(repos = list(
    "octocat/new" = list(),
    "octocat/open" = list(),
    "octocat/same" = list(files = list("a.txt" = "a"))
  ))
  open_pulls("octocat/open", local_mapping("a.txt" = "older"))
  before <- length(github$writes())

  result <- pr_create(
    repo_table("octocat/new", "octocat/open", "octocat/same", "octocat/typo"), "update",
    file_mapping = local_mapping("a.txt" = "a"), dry_run = TRUE, quiet = TRUE
  )

  expect_equal(result$status, c("would_create", "would_update", "unchanged", "error"))
  expect_match(result$message[1:2], "^Would ")
  expect_length(github$writes(), before)
})

test_that("a dry run names the files it would send", {
  local_github(repos = list("octocat/app" = list(files = list("same.txt" = "same"))))
  mapping <- local_mapping("a.txt" = "a", "same.txt" = "same", "docs/b.txt" = "b")

  message <- open_pulls("octocat/app", mapping, dry_run = TRUE)$message

  expect_equal(message, "Would create a pull request with 2 files: a.txt, docs/b.txt")
})

test_that("a failed write opens no pull request, and running again finishes the job", {
  github <- local_github(repos = list("octocat/app" = list()))
  github$fail("^PUT .*/b.txt$", 409, "Conflict", times = 1)
  mapping <- local_mapping("a.txt" = "a", "b.txt" = "b")

  failed <- open_pulls("octocat/app", mapping)
  expect_equal(failed$status, "error")
  expect_equal(failed$pr_url, NA_character_)
  expect_match(failed$message, "b.txt.*Conflict \\(HTTP 409\\)")
  expect_length(github$pulls("octocat/app"), 0)

  before <- length(github$writes())
  again <- open_pulls("octocat/app", mapping)
  expect_equal(again$status, "created")
  expect_equal(github$writes()[-seq_len(before)],
               c("PUT /repos/octocat/app/contents/b.txt", "POST /repos/octocat/app/pulls"))
})

test_that("a pull request that only got some of the files is still pointed to", {
  github <- local_github(repos = list("octocat/app" = list()))
  first <- open_pulls("octocat/app", local_mapping("a.txt" = "a", "b.txt" = "b", "c.txt" = "c"))
  github$fail("^PUT .*/c.txt$", 403, "Forbidden", times = 1)

  failed <- open_pulls("octocat/app", local_mapping("a.txt" = "a2", "b.txt" = "b2", "c.txt" = "c2"))

  expect_equal(failed$status, "error")
  expect_equal(failed$pr_url, first$pr_url)
  expect_match(failed$message, "2 of 3 files")
  expect_match(failed$message, "c.txt.*Forbidden")
})

test_that("a refused pull request is not mistaken for refused files", {
  github <- local_github(repos = list("octocat/app" = list()))
  github$fail("^POST .*/pulls$", 403, "Forbidden", times = 1)
  failed <- open_pulls("octocat/app", local_mapping("a.txt" = "a"))
  expect_equal(failed$status, "error")
  expect_match(failed$message, "pull request.*Forbidden")
})

test_that("files already on the branch still get their pull request", {
  github <- local_github(repos = list("octocat/app" = list()))
  github$fail("^POST .*/pulls$", 500, "Server Error", times = 1)
  mapping <- local_mapping("a.txt" = "a")

  expect_equal(open_pulls("octocat/app", mapping)$status, "error")
  expect_equal(open_pulls("octocat/app", mapping, dry_run = TRUE)$status, "would_create")
  expect_equal(open_pulls("octocat/app", mapping)$status, "created")
  expect_length(github$pulls("octocat/app"), 1)
})

test_that("an existing branch is found however many there are", {
  many <- stats::setNames(rep(list(list()), 40), sprintf("b%02d", 1:40))
  github <- local_github(repos = list("octocat/app" = list(branches = many)))

  result <- open_pulls("octocat/app", local_mapping("a.txt" = "a"), branch = "b40", create_branch = FALSE)

  expect_equal(result$status, "created")
  expect_length(github$branches("octocat/app"), 41)
})

test_that("you are told when the branch was there already, since its commits come along", {
  github <- local_github(repos = list("octocat/app" = list(branches = list(update = list("theirs.txt" = "x")))))
  run <- function(...) open_pulls("octocat/app", local_mapping("a.txt" = "a"), ...)

  dry <- run(dry_run = TRUE)
  expect_equal(dry$status, "would_create")
  expect_match(dry$message, "existing branch.*1 file.*a.txt")

  real <- run()
  expect_equal(real$status, "created")
  expect_match(real$message, "existing branch.*1 file")
})

test_that("create_branch = FALSE skips repositories without the branch", {
  github <- local_github(repos = list("octocat/app" = list()))
  result <- open_pulls("octocat/app", local_mapping("a.txt" = "a"), create_branch = FALSE)
  expect_equal(result$status, "skipped")
  expect_length(github$writes(), 0)
})

test_that("the base branch is never committed to", {
  github <- local_github(repos = list("octocat/app" = list()))
  result <- open_pulls("octocat/app", local_mapping("a.txt" = "a"), branch = "main")
  expect_equal(result$status, "error")
  expect_match(result$message, "main")
  expect_length(github$writes(), 0)
})

test_that("the default branch is never committed to, whatever the base", {
  github <- local_github(repos = list(
    "octocat/app" = list(default_branch = "main", branches = list(develop = list()))
  ))
  # GitHub knows the default branch, even when the table is out of date
  repos <- data.frame(full_name = "octocat/app", default_branch = "develop")
  run <- function(...) open_pulls(repos, local_mapping("a.txt" = "a"), branch = "main", ...)

  for (result in list(run(), run(dry_run = TRUE), run(base_branch = "develop"))) {
    expect_equal(result$status, "error")
    expect_match(result$message, "default branch")
  }
  expect_length(github$writes(), 0)
})

test_that("a merged pull request whose files are all in the base leaves nothing to do", {
  github <- local_github(repos = list("octocat/app" = list()))
  open_pulls("octocat/app", local_mapping("a.txt" = "a"))
  github$merge("octocat/app", 1)

  again <- open_pulls("octocat/app", local_mapping("a.txt" = "a"))
  expect_equal(again$status, "unchanged")
  expect_match(again$message, "matches main")
})

test_that("a branch left behind by a merged pull request isn't used again", {
  for (squash in c(TRUE, FALSE)) {
    github <- local_github(repos = list("octocat/app" = list()))
    first <- open_pulls("octocat/app", local_mapping("a.txt" = "a"))
    github$merge("octocat/app", 1, squash = squash)
    before <- length(github$writes())

    for (dry_run in c(TRUE, FALSE)) {
      result <- open_pulls("octocat/app", local_mapping("a.txt" = "a2"), dry_run = dry_run)
      expect_equal(result$status, "error")
      expect_match(result$message, "merged")
      expect_match(result$message, "branch_name")
      expect_equal(result$pr_url, first$pr_url)
    }
    expect_length(github$writes(), before)
  }
})

test_that("a file changed in the base since the merge is noticed", {
  github <- local_github(repos = list("octocat/app" = list()))
  mapping <- local_mapping("a.txt" = "a")
  open_pulls("octocat/app", mapping)
  github$merge("octocat/app", 1)
  sha <- blob_sha(charToRaw("a"))
  put_file("octocat/app", "a.txt", charToRaw("changed"), "Change it back", branch = "main", sha = sha)

  # The branch still has the right contents, but the base doesn't
  expect_equal(open_pulls("octocat/app", mapping)$status, "error")
  expect_equal(open_pulls("octocat/app", mapping, branch = "again")$status, "created")
})

test_that("once GitHub deletes the merged branch, the same name works again", {
  github <- local_github(repos = list("octocat/app" = list()))
  open_pulls("octocat/app", local_mapping("a.txt" = "a"))
  github$merge("octocat/app", 1, delete_branch = TRUE)

  next_one <- open_pulls("octocat/app", local_mapping("a.txt" = "a2"))
  expect_equal(next_one$status, "created")
  expect_match(next_one$pr_url, "/pull/2$")

  github$merge("octocat/app", 2)
  expect_equal(github$file("octocat/app", "a.txt"), charToRaw("a2"))
})

test_that("a branch that has moved on since its merge is used like any other", {
  github <- local_github(repos = list("octocat/app" = list()))
  open_pulls("octocat/app", local_mapping("a.txt" = "a"), branch = "develop")
  github$merge("octocat/app", 1, squash = FALSE)
  put_file("octocat/app", "more.txt", charToRaw("x"), "Go on", branch = "develop")

  result <- open_pulls("octocat/app", local_mapping("a.txt" = "a2"), branch = "develop")
  expect_equal(result$status, "created")
  expect_match(result$message, "existing branch")
})

test_that("a pull request that someone closed isn't opened again without new contents", {
  github <- local_github(repos = list("octocat/app" = list()))
  first <- open_pulls("octocat/app", local_mapping("a.txt" = "a"))
  github$close("octocat/app", 1)

  again <- open_pulls("octocat/app", local_mapping("a.txt" = "a"))
  expect_equal(again$status, "unchanged")
  expect_match(again$message, "closed")
  expect_equal(again$pr_url, first$pr_url)

  expect_equal(open_pulls("octocat/app", local_mapping("a.txt" = "a2"))$status, "created")
  expect_length(github$pulls("octocat/app"), 2)
})

test_that("a missing base branch is an error", {
  local_github(repos = list("octocat/app" = list()))
  result <- open_pulls("octocat/app", local_mapping("a.txt" = "a"), base_branch = "nope", dry_run = TRUE)
  expect_equal(result$status, "error")
  expect_match(result$message, "nope")
})

test_that("one repository failing doesn't stop the rest", {
  local_github(repos = list("octocat/archived" = list(archived = TRUE), "octocat/app" = list()))
  result <- open_pulls(c("octocat/archived", "octocat/app"), local_mapping("a.txt" = "a"))
  expect_equal(result$status, c("error", "created"))
  expect_match(result$message[1], "archived")
})

test_that("missing local files are left out and named", {
  github <- local_github(repos = list("octocat/app" = list()))
  mapping <- c(local_mapping("a.txt" = "a"), list("templates/gone.yml" = "gone.yml"))

  result <- open_pulls("octocat/app", mapping)

  expect_equal(result$status, "created")
  expect_match(result$message, "templates/gone.yml", fixed = TRUE)
  expect_null(github$file("octocat/app", "gone.yml", "update"))
})

test_that("one local file can go to two places", {
  github <- local_github(repos = list("octocat/app" = list()))
  source <- local_source("a")
  open_pulls("octocat/app", stats::setNames(list("one.txt", "two.txt"), c(source, source)))
  expect_equal(github$file("octocat/app", "one.txt", "update"), charToRaw("a"))
  expect_equal(github$file("octocat/app", "two.txt", "update"), charToRaw("a"))
})

test_that("bad input stops before any request", {
  github <- local_github(repos = list("octocat/app" = list()))
  repos <- repo_table("octocat/app")
  mapping <- local_mapping("a.txt" = "a")

  expect_error(pr_create(repos, "b", body = "", file_mapping = mapping), "title")
  expect_error(pr_create(repos, "b", title = "t", file_mapping = mapping), "body")
  expect_error(pr_create(repos, "b", title = "", body = "", file_mapping = mapping), "title")
  expect_error(open_pulls(repos, mapping, branch = ""), "branch_name")
  expect_error(open_pulls(repos, mapping, base_branch = " "), "base_branch")
  for (path in c(".github/workflows/", "/a.txt", ".github\\a.txt", "")) {
    expect_error(open_pulls(repos, stats::setNames(list(path), names(mapping))), "file_mapping")
  }
  expect_error(open_pulls(repos, list()), "empty")
  expect_error(open_pulls(repos, list("a.txt")), "named")
  expect_error(open_pulls(repos, list("gone.yml" = "a")), "exist")
  expect_error(open_pulls(repos, stats::setNames(list("a"), tempdir())), "directory")
  expect_error(open_pulls(repos, c(mapping, local_mapping("a.txt" = "other"))), "a.txt")
  expect_error(open_pulls(repos["full_name"], mapping), "default_branch")
  expect_no_error(open_pulls(repos["full_name"], mapping, base_branch = "main", dry_run = TRUE))
  expect_length(github$writes(), 0)
})

test_that("a pull request can go without a description", {
  local_github(repos = list("octocat/app" = list(), "octocat/other" = list()))
  open <- function(repo, body) {
    pr_create(
      repo_table(repo), "update", title = "t", body = body,
      file_mapping = local_mapping("a.txt" = "a"), quiet = TRUE
    )$status
  }
  expect_equal(open("octocat/app", NULL), "created")
  expect_equal(open("octocat/other", ""), "created")
})

test_that("no repositories is an empty result, not a crash", {
  local_github()
  result <- open_pulls(repo_table(), local_mapping("a.txt" = "a"))
  expect_equal(nrow(result), 0)
  expect_named(result, c("repository", "pr_url", "status", "message"))
})

test_that("quiet = TRUE prints nothing and otherwise the summary comes once", {
  local_github(repos = list("octocat/app" = list()))
  mapping <- local_mapping("a.txt" = "a")

  expect_silent(open_pulls("octocat/app", mapping))

  shown <- cli::cli_fmt(visible <- withVisible(
    pr_create(repo_table("octocat/app"), "update", title = "t", body = "b", file_mapping = mapping)
  )$visible)
  expect_equal(sum(grepl("Pull Request Summary", shown)), 1)
  expect_false(visible)
})

test_that("the console output reads well", {
  local_github(repos = list(
    "octocat/new" = list(),
    "octocat/open" = list(),
    "octocat/same" = list(files = list("ci.yml" = "x")),
    "octocat/archived" = list(archived = TRUE)
  ))
  withr::local_dir(withr::local_tempdir())
  writeBin(charToRaw("older"), "ci.yml")
  open_pulls("octocat/open", list("ci.yml" = "ci.yml"))
  writeBin(charToRaw("x"), "ci.yml")
  run <- function(...) {
    pr_create(
      repo_table("octocat/new", "octocat/open", "octocat/same", "octocat/archived"), "update",
      title = "t", body = "b", file_mapping = list("ci.yml" = "ci.yml", "lint.R" = ".lintr"), ...
    )
  }

  expect_snapshot(run(dry_run = TRUE))
  expect_snapshot(run())
})
