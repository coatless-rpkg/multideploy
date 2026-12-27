test_that("orgs() lists your organizations", {
  local_github(orgs = c("my-org", "other-org"))

  expect_equal(
    orgs(quiet = TRUE),
    data.frame(
      login = c("my-org", "other-org"),
      url = paste0("https://api.github.com/orgs/", c("my-org", "other-org"))
    )
  )
  expect_message(orgs(), "Found 2 organizations")
  expect_no_message(orgs(quiet = TRUE))
})

test_that("orgs() returns an empty data frame when there are none", {
  local_github()

  none <- orgs(quiet = TRUE)
  expect_equal(nrow(none), 0)
  expect_named(none, c("login", "url"))
})

test_that("orgs() says when max_pages cut the listing short", {
  local_github(orgs = paste0("org", 1:5))
  expect_notice(orgs(per_page = 2, max_pages = 2), "max_pages")
})
