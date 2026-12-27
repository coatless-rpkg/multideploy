# the console output reads well

    Code
      file_deploy("ci.yml", ".github/ci.yml", repos[1, ], dry_run = TRUE)
    Message
      
      -- File Deployment -------------------------------------------------------------
      i Source: 'ci.yml'
      i Target: '.github/ci.yml'
      i Repositories: 1
      ! Dry run: nothing will be changed
      > octocat/new: Would create the file
      
      -- Deployment Summary --
      
      > would_create: 1 repository

---

    Code
      file_deploy("ci.yml", "ci.yml", repos)
    Message
      
      -- File Deployment -------------------------------------------------------------
      i Source: 'ci.yml'
      i Target: 'ci.yml'
      i Repositories: 4
      v octocat/new: File created
      v octocat/old: File updated
      i octocat/same: Already up to date
      x octocat/archived: Repository was archived so is read-only (HTTP 403)
      
      -- Deployment Summary --
      
      v created: 1 repository
      v updated: 1 repository
      i unchanged: 1 repository
      x error: 1 repository
      
      -- Error Details 
      x octocat/archived: Repository was archived so is read-only (HTTP 403)

