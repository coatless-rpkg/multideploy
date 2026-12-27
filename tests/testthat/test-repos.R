# An organization, two people, and a repository that octocat only helps with
local_accounts <- function(user = "octocat", env = parent.frame()) {
  local_github(
    user = user, orgs = "my-org", env = env,
    repos = list(
      "my-org/api-auth" = list(),
      "my-org/api-billing" = list(private = TRUE, default_branch = "master"),
      "my-org/website" = list(),
      "octocat/dotfiles" = list(),
      "octocat/diary" = list(private = TRUE),
      "hadley/helped" = list(collaborator = TRUE),
      "hadley/secret" = list(private = TRUE)
    )
  )
}

names_of <- function(...) repos(..., quiet = TRUE)$name

test_that("an organization's private repositories are listed", {
  local_accounts()

  expect_equal(
    repos("my-org", quiet = TRUE),
    data.frame(
      name = c("api-auth", "api-billing", "website"),
      full_name = c("my-org/api-auth", "my-org/api-billing", "my-org/website"),
      default_branch = c("main", "master", "main"),
      private = c(FALSE, TRUE, FALSE)
    )
  )
  expect_equal(names_of("my-org", type = "all"), c("api-auth", "api-billing", "website"))
  expect_equal(names_of("my-org", type = "public"), c("api-auth", "website"))
  expect_equal(names_of("my-org", type = "private"), "api-billing")
})

test_that("your own account lists only what you own, unless you ask for more", {
  local_accounts()

  expect_equal(names_of("octocat"), c("diary", "dotfiles"))
  expect_equal(names_of("Octocat"), c("diary", "dotfiles"))
  expect_equal(names_of("octocat", type = "public"), "dotfiles")
  expect_equal(names_of("octocat", type = "private"), "diary")
  expect_equal(names_of("octocat", type = "member"), "helped")
  expect_equal(names_of("octocat", type = "all"), c("helped", "diary", "dotfiles"))
})

test_that("someone else's account lists only public repositories", {
  local_accounts()

  expect_equal(names_of("hadley"), "helped")
  expect_equal(names_of("hadley", type = "public"), "helped")
  expect_equal(names_of("hadley", type = "private"), character())
})

test_that("public repositories can be listed without signing in", {
  local_accounts(user = NULL)
  expect_equal(names_of("octocat"), "dotfiles")
})

test_that("an account that doesn't exist is an error", {
  local_accounts()
  expect_error(repos("nobody", quiet = TRUE), class = "http_error_404")
})

test_that("filter_regex matches names and an empty result keeps its columns", {
  local_accounts()

  api <- repos("my-org", filter_regex = "^api-", quiet = TRUE)
  expect_equal(api$name, c("api-auth", "api-billing"))

  website <- repos("my-org", filter_regex = "site", quiet = TRUE)
  expect_equal(row.names(website), "1")

  none <- repos("my-org", filter_regex = "nothing", quiet = TRUE)
  expect_equal(nrow(none), 0)
  expect_named(none, c("name", "full_name", "default_branch", "private"))
})

test_that("an unknown type is an error that lists the choices", {
  local_accounts()
  expect_error(repos("my-org", type = "everything"), "owner")
})

test_that("a listing cut short by max_pages says so", {
  local_github(orgs = "my-org", repos = stats::setNames(rep(list(list()), 5), paste0("my-org/r", 1:5)))

  expect_notice(repos("my-org", per_page = 2, max_pages = 2), "max_pages")
  expect_no_notice(repos("my-org", per_page = 2, max_pages = 3), "max_pages")
})

test_that("repos() reports what it found, and nothing when quiet", {
  local_accounts()

  expect_message(repos("my-org"), "Found 3 repositories")
  expect_message(repos("my-org", type = "private"), "Found 1 repository")
  expect_message(repos("my-org", filter_regex = "^api-"), "2 of 3 repositories")
  expect_no_message(repos("my-org", filter_regex = "^api-", quiet = TRUE))
})
