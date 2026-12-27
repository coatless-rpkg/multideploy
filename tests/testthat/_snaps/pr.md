# the console output reads well

    Code
      run(dry_run = TRUE)
    Message
      
      -- Pull Request Creation -------------------------------------------------------
      i Branch name: "update"
      i Files: 1
      i Repositories: 4
      ! Left out, because it doesn't exist: 'lint.R'
      ! Dry run: nothing will be changed
      > octocat/new: Would create a pull request with 1 file: ci.yml (left out:
        lint.R)
      > octocat/open: Would update 1 file in the open pull request: ci.yml (left out:
        lint.R)
      i octocat/same: Every file already matches main (left out: lint.R)
      > octocat/archived: Would create a pull request with 1 file: ci.yml (left out:
        lint.R)
      
      -- Pull Request Summary --
      
      > would_create: 2 repositories
      > would_update: 1 repository
      i unchanged: 1 repository
      
      -- Pull Requests 
      * octocat/open: <https://github.com/octocat/open/pull/1>

---

    Code
      run()
    Message
      
      -- Pull Request Creation -------------------------------------------------------
      i Branch name: "update"
      i Files: 1
      i Repositories: 4
      ! Left out, because it doesn't exist: 'lint.R'
      v octocat/new: Created a pull request with 1 file (left out: lint.R)
      v octocat/open: Updated 1 file in the open pull request (left out: lint.R)
      i octocat/same: Every file already matches main (left out: lint.R)
      x octocat/archived: Repository was archived so is read-only (HTTP 403)
      
      -- Pull Request Summary --
      
      v created: 1 repository
      v updated: 1 repository
      i unchanged: 1 repository
      x error: 1 repository
      
      -- Pull Requests 
      * octocat/new: <https://github.com/octocat/new/pull/1>
      * octocat/open: <https://github.com/octocat/open/pull/1>
      
      -- Error Details 
      x octocat/archived: Repository was archived so is read-only (HTTP 403)

