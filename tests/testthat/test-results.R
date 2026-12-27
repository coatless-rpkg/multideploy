results <- structure(
  data.frame(repository = c("a/b", "a/c", "a/d"), status = c("error", "created", "error"), message = c("x", "y", "z")),
  class = c("file_deploy_result", "data.frame")
)

test_that("printing part of a result still works", {
  expect_no_error(cli::cli_fmt(print(results[results$status == "error", ])))
  expect_no_error(cli::cli_fmt(print(results[0, ])))
  expect_output(print(results["repository"]), "a/b")
})

test_that("counts use the singular for one repository", {
  shown <- cli::cli_fmt(print(results))
  expect_match(shown, "created: 1 repository$", all = FALSE)
  expect_match(shown, "error: 2 repositories$", all = FALSE)
})

test_that("braces in an error message are printed as they are", {
  results$message[1] <- "unexpected {token}"
  expect_match(cli::cli_fmt(print(results)), "unexpected {token}", fixed = TRUE, all = FALSE)
})

test_that("a long message wraps between words", {
  withr::local_options(cli.width = 60)
  results$message[1] <- "Would create a pull request with 2 files: .github/workflows/ci.yml, .lintr"

  shown <- cli::cli_fmt(print(results))

  expect_true(all(nchar(shown) <= 60))
  expect_match(shown, "^  .*[.]github/workflows/ci[.]yml", all = FALSE)
})

test_that("repositories may come as factors, as read.csv() can make them", {
  local_github(repos = list("octocat/app" = list(default_branch = "master")))
  repos <- data.frame(full_name = factor("octocat/app"), default_branch = factor("master"))

  deployed <- file_deploy(local_source("x"), "a.txt", repos, quiet = TRUE)
  expect_equal(deployed$repository, "octocat/app")
  expect_equal(deployed$status, "created")

  opened <- pr_create(
    repos, "update", title = "t", body = "b",
    file_mapping = local_mapping("a.txt" = "y"), quiet = TRUE
  )
  expect_equal(opened$status, "created")
})
