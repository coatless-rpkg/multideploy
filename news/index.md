# Changelog

## multideploy 0.1.0

CRAN release: 2025-08-27

### Initial Release

This is the first release of the
[multideploy](https://r-pkg.thecoatlessprofessor.com/multideploy/)
package, providing tools for deploying file changes across multiple
GitHub repositories.

#### Features

##### Repository Management

- [`repos()`](https://r-pkg.thecoatlessprofessor.com/multideploy/reference/repos.md):
  List repositories for a user or organization, with filtering options
- [`orgs()`](https://r-pkg.thecoatlessprofessor.com/multideploy/reference/orgs.md):
  List organizations for the authenticated user

##### File Operations

- [`file_content()`](https://r-pkg.thecoatlessprofessor.com/multideploy/reference/file_content.md):
  Retrieve contents of a file from a GitHub repository
- [`file_update()`](https://r-pkg.thecoatlessprofessor.com/multideploy/reference/file_update.md):
  Create or update a file in a GitHub repository
- [`file_mapping()`](https://r-pkg.thecoatlessprofessor.com/multideploy/reference/file_mapping.md):
  Create a mapping between local files and their target paths in
  repositories
- [`file_deploy()`](https://r-pkg.thecoatlessprofessor.com/multideploy/reference/file_deploy.md):
  Deploy a file to multiple GitHub repositories

##### Pull Request Operations

- [`pr_create()`](https://r-pkg.thecoatlessprofessor.com/multideploy/reference/pr_create.md):
  Create a pull request for changes in multiple repositories

#### Other Features

- Dry run mode `dry_run = TRUE` to preview changes without making actual
  commits
- Support for processing entire directories of files while preserving or
  flattening structure
- Detailed documentation with examples for all functions
