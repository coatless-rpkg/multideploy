# multideploy (development version)

## Before you update: private repositories are listed too

`repos()` now includes the private repositories that your token can see, in your
organizations and in your own account. Version 0.1.0 only ever listed public
ones, even with `type = "private"`. If a script should leave private
repositories alone, change it to `repos("my-org", type = "public")`.

## Results you can rely on

- `file_deploy()` and `pr_create()` now give every repository the status it
  deserves. A change that GitHub refused used to count as `"updated"` or
  `"created"`, and other failures in `pr_create()` left the status empty. Both are
  now `"error"`, with GitHub's own message.
- An expired token, a mistyped repository, and a branch that doesn't exist are
  errors. They used to look like a file that wasn't there yet.
- A second run sees what the first one changed. With gh 1.5.0 or later, it could
  see files as they were up to a minute earlier.
- Files arrive byte for byte, whether they are text, binary, or empty, and are
  compared the same way.
- Files and branches with a `#`, `?`, or `%` in their name lead to the right
  place. Deploying to `Annual%20Report.md` used to replace `Annual Report.md`.
- Mistakes in the arguments stop the call before any repository is touched. That
  includes a folder where the path of a file is needed, such as
  `".github/workflows/"`.

## Pull requests

- Running `pr_create()` again adds to the open pull request, with the status
  `"updated"`. It used to fail.
- Only files that differ are committed. Where every file matches, the status is
  `"unchanged"`, and there is no branch or pull request.
- Every pull request goes into the repository's own default branch. The default
  branch of the first repository used to be applied to all of them.
- `pr_create()` never commits to a repository's default branch. It used to, if you
  gave it as `branch_name` along with another `base_branch`.
- If GitHub refuses one of the files, no pull request is opened in that
  repository. The message names the file and says how many went before it.
- A branch left behind by a merged pull request isn't used again, since that can
  lead to conflicts. You are asked to delete it or to choose another
  `branch_name`.
- A pull request that someone closed without merging isn't opened again, unless
  you change the files.
- The branch is found in repositories with more than 30 branches.

## Choosing repositories and files

- `repos()` and `orgs()` tell you when `max_pages` cut the list short, and no
  longer stop after the first page when `per_page` is above 100.
- `file_mapping()` tells you when it left out hidden files such as `.lintr`, and
  has a new argument `hidden` to include them.
- `file_mapping()` warns you when two files would land on the same path.
  `pr_create()` refuses such a mapping.
- If you name a file that `dir` also contains, `file_mapping()` uses the path you
  gave it. The path made from `dir` used to win.
- `file_content()` has a new argument `quiet`, and reads files larger than 1 MB.
- `file_update()` stops when `content` has more than one element. It used to
  write only the first.

## Output

- `quiet = TRUE` works everywhere. `file_deploy()` and `pr_create()` used to stop
  with an error about a progress bar, and `file_mapping()` was not quiet.
- `file_deploy()` and `pr_create()` return their result invisibly, after printing
  a summary. The summary used to appear twice for `file_deploy()`.
- The text in the `message` column has changed. The words in `status` have not,
  but `pr_create()` now also uses `"updated"`, `"unchanged"`, and
  `"would_update"`.

## Documentation

- Three new articles run against a pretend GitHub, so their output is real:
  `vignette("multideploy")`, `vignette("mapping-files")`, and
  `vignette("pull-requests")`. The first one shows how to practice on it yourself.
- Diagrams show how a rollout works, how target paths are built, how each
  repository gets its status, and what happens in a pull request.
- A new hex logo: one file parachuting into several places. It comes in light and
  dark, moving and still.
- The website has a dark mode and search.

## Requirements

- R 4.0.0, gh 1.4.0, and cli 3.6.0 or later.
- Building the vignettes takes the Quarto command line tools. Installing the
  package doesn't.

# multideploy 0.1.0

## Initial Release

This is the first release of the `{multideploy}` package, providing tools for 
deploying file changes across multiple GitHub repositories.

### Features

#### Repository Management

- `repos()`: List repositories for a user or organization, with filtering options
- `orgs()`: List organizations for the authenticated user

#### File Operations

- `file_content()`: Retrieve contents of a file from a GitHub repository
- `file_update()`: Create or update a file in a GitHub repository
- `file_mapping()`: Create a mapping between local files and their target paths in repositories
- `file_deploy()`: Deploy a file to multiple GitHub repositories

#### Pull Request Operations

- `pr_create()`: Create a pull request for changes in multiple repositories

### Other Features

- Dry run mode `dry_run = TRUE` to preview changes without making actual commits
- Support for processing entire directories of files while preserving or flattening structure
- Detailed documentation with examples for all functions
