# Print method for `"file_deploy_result"` objects

This method provides a formatted summary of file deployment results,
showing counts by status and details for any errors encountered.

## Usage

``` r
# S3 method for class 'file_deploy_result'
print(x, ...)
```

## Arguments

- x:

  An object of class `"file_deploy_result"` as returned by
  [`file_deploy()`](https://r-pkg.thecoatlessprofessor.com/multideploy/reference/file_deploy.md)

- ...:

  Additional arguments passed to other print methods (not used)

## Value

Invisibly returns the original input data frame unchanged.

Displays a formatted summary of deployment results to the console.

## Examples

``` r
if (FALSE) { # interactive()
# Get list of repositories
repositories <- repos("my-organization")

# Deploy files
results <- file_deploy("local/file.R", "remote/file.R", repositories)

# Explicitly print the summary
print(results)
}
```
