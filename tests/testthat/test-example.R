test_that("the example from the articles can be followed without a token", {
  withr::local_options(httr2_mock = NULL)
  withr::local_envvar(GITHUB_PAT = NA, GITHUB_TOKEN = NA)
  withr::local_dir(withr::local_tempdir())

  expect_message(github <- use_fake_github(), "httr2_mock = NULL")
  example_templates()

  targets <- repos("my-org", filter_regex = "^api-", quiet = TRUE)
  expect_equal(nrow(targets), 4)
  mapping <- file_mapping(
    dir = "templates", target_prefix = ".github/", preserve_structure = TRUE, quiet = TRUE
  )
  expect_true(all(file.exists(names(mapping))))

  deploy <- function(...) {
    file_deploy("templates/workflows/ci.yml", ".github/workflows/ci.yml", targets, ..., quiet = TRUE)$status
  }
  expect_equal(deploy(dry_run = TRUE), c("would_update", "would_create", "unchanged", "would_update"))
  expect_equal(deploy(), c("updated", "created", "unchanged", "error"))
})

test_that("the example templates never replace a file of your own", {
  withr::local_dir(withr::local_tempdir())
  dir.create("templates/workflows", recursive = TRUE)
  writeLines("mine", "templates/workflows/release.yml")

  expect_error(example_templates(), "templates/workflows/release.yml", fixed = TRUE)

  expect_equal(readLines("templates/workflows/release.yml"), "mine")
  expect_length(list.files("templates", recursive = TRUE, all.files = TRUE), 1)

  example_templates("practice")
  expect_no_error(example_templates("practice"))
})
