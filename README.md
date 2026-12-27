
<!-- README.md is generated from README.Rmd. Please edit that file -->

# multideploy <picture><source media="(prefers-color-scheme: dark)" srcset="man/figures/multideploy-logo-dark.svg"><img src="man/figures/multideploy-logo.svg" align="right" width="139" alt="The multideploy hex logo: three parachutes, each carrying a file" /></picture>

<!-- badges: start -->

[![CRAN
status](https://www.r-pkg.org/badges/version/multideploy)](https://CRAN.R-project.org/package=multideploy)
[![R-CMD-check](https://github.com/coatless-rpkg/multideploy/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/coatless-rpkg/multideploy/actions/workflows/R-CMD-check.yaml)
[![Lifecycle:
experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)
<!-- badges: end -->

multideploy sends the same files to many GitHub repositories. Use it to
keep CI workflows, linter settings, contributing guides, and other
shared files the same everywhere, by opening a pull request in each
repository or by committing directly.

<div class="diagram">

<img src="man/figures/diagram-workflow.svg" width="720" alt="repos() lists your repositories and file_mapping() says which file goes where. pr_create() or file_deploy() sends the files, and you get one row back for each repository." />

</div>

- **Look first.** `dry_run = TRUE` shows what would happen in every
  repository and changes nothing.
- **Run it again whenever you like.** Only files that are missing or
  different get a commit, and an open pull request is updated, not
  opened twice.
- **See what went wrong.** One failure doesn’t stop the rest, and its
  row in the result says why, in GitHub’s own words.

## Installation

Install the released version from CRAN:

``` r
install.packages("multideploy")
```

Or the development version from
[GitHub](https://github.com/coatless-rpkg/multideploy):

``` r
# install.packages("remotes")
remotes::install_github("coatless-rpkg/multideploy")
```

## Connect to GitHub

multideploy uses the [gh](https://gh.r-lib.org/) package, which finds
the token that you already use with git. If you don’t have one yet,
[create it](https://github.com/settings/tokens) and store it once:

``` r
gitcreds::gitcreds_set()
```

The token has to be allowed to change the repositories. For files in
`.github/workflows/`, a classic token also needs the `workflow` scope,
and a fine-grained token the Workflows permission.

## Example

Choose the repositories, and say which local file goes where:

``` r
library(multideploy)

targets <- repos("my-org", filter_regex = "^api-")
#> ℹ 4 of 5 repositories for "my-org" match "^api-"

mapping <- file_mapping(
  "templates/workflows/ci.yml" = ".github/workflows/ci.yml",
  "templates/.lintr" = ".lintr"
)
#> ℹ Created file mapping with 2 files
```

Take out `dry_run = TRUE` when you like what you see:

``` r
pr_create(
  repos = targets,
  branch_name = "shared-config",
  title = "Use the shared configuration",
  body = "Brings the workflow and linter settings up to date.",
  file_mapping = mapping,
  dry_run = TRUE
)
#> 
#> ── Pull Request Creation ───────────────────────────────────────────────────
#> ℹ Branch name: "shared-config"
#> ℹ Files: 2
#> ℹ Repositories: 4
#> ! Dry run: nothing will be changed
#> → my-org/api-auth: Would create a pull request with 2 files:
#>   .github/workflows/ci.yml, .lintr
#> → my-org/api-billing: Would create a pull request with 2 files:
#>   .github/workflows/ci.yml, .lintr
#> ℹ my-org/api-cart: Every file already matches main
#> → my-org/api-legacy: Would create a pull request with 2 files:
#>   .github/workflows/ci.yml, .lintr
#> 
#> ── Pull Request Summary ──
#> 
#> → would_create: 3 repositories
#> ℹ unchanged: 1 repository
```

To commit a single file straight to the default branch, without a pull
request, use `file_deploy()`:

``` r
file_deploy(
  source_file = "templates/workflows/ci.yml",
  target_path = ".github/workflows/ci.yml",
  repos = targets
)
```

## Learn more

- `vignette("multideploy")` takes you from a token to your first pull
  requests. You can follow along without touching a repository.
- `vignette("mapping-files")` maps whole folders, and explains how
  target paths are put together.
- `vignette("pull-requests")` covers what happens in each repository,
  running a rollout again, and what GitHub’s errors mean.

All of them are on the
[website](https://r-pkg.thecoatlessprofessor.com/multideploy/), next to
the help page of every function.

## License

AGPL (\>= 3)
