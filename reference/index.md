# Package index

## Repository Management

Functions for working with GitHub repositories and organizations

- [`repos()`](https://r-pkg.thecoatlessprofessor.com/multideploy/reference/repos.md)
  : List repositories for a user or organization
- [`orgs()`](https://r-pkg.thecoatlessprofessor.com/multideploy/reference/orgs.md)
  : List organizations for the authenticated user

## File Operations

Functions for working with files in GitHub repositories

- [`file_content()`](https://r-pkg.thecoatlessprofessor.com/multideploy/reference/file_content.md)
  : Retrieve the content of a file from a GitHub repository

- [`file_update()`](https://r-pkg.thecoatlessprofessor.com/multideploy/reference/file_update.md)
  : Create or update a file in a GitHub repository

- [`file_mapping()`](https://r-pkg.thecoatlessprofessor.com/multideploy/reference/file_mapping.md)
  : Create a file mapping for multi-repository deployment

- [`print(`*`<file_mapping>`*`)`](https://r-pkg.thecoatlessprofessor.com/multideploy/reference/print.file_mapping.md)
  : Print method for file_mapping objects

- [`file_deploy()`](https://r-pkg.thecoatlessprofessor.com/multideploy/reference/file_deploy.md)
  : Deploy a file to multiple GitHub repositories

- [`print(`*`<file_deploy_result>`*`)`](https://r-pkg.thecoatlessprofessor.com/multideploy/reference/print.file_deploy_result.md)
  :

  Print method for `"file_deploy_result"` objects

## Pull Request Creation

Functions for creating pull requests across repositories

- [`pr_create()`](https://r-pkg.thecoatlessprofessor.com/multideploy/reference/pr_create.md)
  : Create a pull request for changes in multiple repositories
- [`print(`*`<pr_create_result>`*`)`](https://r-pkg.thecoatlessprofessor.com/multideploy/reference/print.pr_create_result.md)
  : Print method for pr_create_result objects
