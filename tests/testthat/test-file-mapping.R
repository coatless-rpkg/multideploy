# A directory of templates like one you would deploy, including hidden files
local_templates <- function(name = "templates", env = parent.frame()) {
  root <- file.path(withr::local_tempdir(.local_envir = env), name)
  for (path in c("README.md", "R/utils.R", "docs/README.md", ".lintr", ".github/ci.yml", ".git/HEAD", ".DS_Store")) {
    dir.create(file.path(root, dirname(path)), recursive = TRUE, showWarnings = FALSE)
    writeLines(path, file.path(root, path))
  }
  root
}

# The mapping as a plain list whose names are relative to the directory
targets <- function(root, ...) {
  mapping <- file_mapping(dir = root, ..., quiet = TRUE)
  stats::setNames(unlist(mapping), substring(names(mapping), nchar(root) + 2))
}

test_that("explicit pairs are kept as given", {
  source <- local_source("x")
  mapping <- file_mapping("one.txt" = "a.txt", "two.txt" = "b/c.txt", quiet = TRUE)
  expect_s3_class(mapping, c("file_mapping", "list"), exact = TRUE)
  expect_equal(unclass(mapping), list("one.txt" = "a.txt", "two.txt" = "b/c.txt"))
})

test_that("files from a directory keep their name, or their folders too", {
  root <- local_templates()
  expect_equal(
    targets(root, pattern = "[.]R$", target_prefix = "backup/"),
    c("R/utils.R" = "backup/utils.R")
  )
  expect_equal(
    targets(root, preserve_structure = TRUE),
    c("R/utils.R" = "R/utils.R", "README.md" = "README.md", "docs/README.md" = "docs/README.md")
  )
})

test_that("the directory's name can hold regular expression characters or end in a slash", {
  root <- local_templates("my (new) [templates]+")
  expect_equal(targets(root, pattern = "[.]R$", preserve_structure = TRUE), c("R/utils.R" = "R/utils.R"))

  mapping <- file_mapping(dir = paste0(root, "/"), pattern = "[.]R$", preserve_structure = TRUE, quiet = TRUE)
  expect_equal(names(mapping), file.path(root, "R/utils.R"))
  expect_equal(mapping[[1]], "R/utils.R")
})

test_that("hidden files are left out with a notice, unless asked for", {
  root <- local_templates()

  expect_notice(
    file_mapping(dir = root, preserve_structure = TRUE),
    "Left out 2 hidden files. To include them, use `hidden = TRUE`"
  )
  expect_setequal(
    targets(root, preserve_structure = TRUE, hidden = TRUE),
    c("README.md", "R/utils.R", "docs/README.md", ".lintr", ".github/ci.yml")
  )
  file.remove(file.path(root, ".lintr"))
  expect_notice(
    file_mapping(dir = root, preserve_structure = TRUE),
    "Left out 1 hidden file. To include it, use"
  )
  expect_no_notice(file_mapping(dir = root, preserve_structure = TRUE, hidden = TRUE), "hidden")
  expect_no_notice(file_mapping(dir = root, pattern = "[.]R$"), "hidden")
})

test_that("a hidden file that you name yourself doesn't count as left out", {
  root <- local_templates()
  map <- function(...) {
    named <- stats::setNames(as.list(c(...)), file.path(root, c(...)))
    do.call(file_mapping, c(named, dir = root, preserve_structure = TRUE))
  }

  expect_notice(map(".lintr"), "Left out 1 hidden file")
  expect_no_notice(map(".lintr", ".github/ci.yml"), "hidden")
})

test_that("the .git file of a worktree or submodule is left out like the folder", {
  root <- local_templates()
  unlink(file.path(root, ".git"), recursive = TRUE)
  writeLines("gitdir: elsewhere", file.path(root, ".git"))

  expect_false(".git" %in% targets(root, preserve_structure = TRUE, hidden = TRUE))
})

test_that("an explicit pair wins over the directory", {
  root <- local_templates()
  mapping <- do.call(file_mapping, c(
    stats::setNames(list("elsewhere.R"), file.path(root, "R/utils.R")),
    list(dir = root, preserve_structure = TRUE, quiet = TRUE)
  ))
  expect_equal(mapping[[file.path(root, "R/utils.R")]], "elsewhere.R")
  expect_length(mapping, 3)
})

test_that("an explicit pair wins however the path is written", {
  root <- local_templates()
  withr::local_dir(dirname(root))
  spellings <- list("./templates/R/utils.R", "templates//R/utils.R", file.path(root, "R/utils.R"))

  for (source in spellings) {
    named <- stats::setNames(list("elsewhere.R"), source)
    mapping <- do.call(file_mapping, c(named, dir = "templates", preserve_structure = TRUE, quiet = TRUE))
    expect_equal(mapping[[1]], "elsewhere.R")
    expect_length(mapping, 3)
  }
})

test_that("two files landing on one path is pointed out", {
  root <- local_templates()
  expect_notice(file_mapping(dir = root), "same path: .*README.md")
  expect_notice(file_mapping(dir = root), "preserve_structure = TRUE")
  expect_no_notice(file_mapping(dir = root, preserve_structure = TRUE), "same path")

  # Folders have nothing to do with it here, so no advice about them
  one <- file.path(root, "README.md")
  two <- file.path(root, "docs/README.md")
  mapping <- stats::setNames(list("a.md", "a.md"), c(one, two))
  expect_notice(do.call(file_mapping, mapping), "same path: .*a.md")
  expect_no_notice(do.call(file_mapping, mapping), "preserve_structure")
})

test_that("no matching files gives an empty mapping and says so", {
  root <- local_templates()
  expect_notice(mapping <- file_mapping(dir = root, pattern = "nothing"), "No files")
  expect_s3_class(mapping, "file_mapping")
  expect_length(mapping, 0)
})

test_that("missing local files are pointed out", {
  expect_notice(file_mapping("nope.txt" = "a.txt"), "nope.txt")
})

test_that("quiet = TRUE says nothing", {
  root <- local_templates()
  expect_silent(file_mapping("nope.txt" = "a.txt", dir = root, quiet = TRUE))
  expect_silent(file_mapping(dir = root, pattern = "nothing", quiet = TRUE))
})

test_that("mistakes are errors", {
  expect_error(file_mapping("a.txt"), "named")
  expect_error(file_mapping("a.txt" = 1), "named")
  expect_error(file_mapping(dir = "nope"), "does not exist")
})

test_that("printing shows where each file goes and which are missing", {
  withr::local_dir(withr::local_tempdir())
  file.create("ci.yml", "lint.R")
  mapping <- file_mapping(
    "ci.yml" = ".github/workflows/ci.yml", "lint.R" = ".lintr", "nope.txt" = "a.txt",
    quiet = TRUE
  )
  expect_snapshot(print(mapping))
  expect_snapshot(print(mapping, max_files = 1))
  expect_snapshot(print(file_mapping(quiet = TRUE)))
})
