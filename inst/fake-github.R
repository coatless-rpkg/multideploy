# A pretend GitHub, kept entirely in memory.
#
# The articles and the tests run against it, so the output in the documentation
# is real and nothing ever reaches github.com. To practice with the organization
# from the articles, and a `templates` folder in your working directory:
#
#   source(system.file("fake-github.R", package = "multideploy"))
#   use_fake_github()
#   example_templates()
#
# It answers the HTTP requests that gh sends, so gh still builds every URL and
# raises every error itself. Only the parts of the API that multideploy uses
# are here.

use_fake_github <- function(github = example_github()) {
  options(httr2_mock = github$respond)
  message(
    "Using a pretend GitHub. To go back to the real one, restart R or run\n",
    "options(httr2_mock = NULL)"
  )
  invisible(github)
}

# The example from the articles ----------------------------------------------

example_files <- list(
  "workflows/ci.yml" = "on: [push, pull_request]
jobs:
  test:
    runs-on: ubuntu-latest
    steps:
      - uses: actions/checkout@v4
      - run: make test
",
  "workflows/release.yml" = "on:
  push:
    tags: ['v*']
jobs:
  release:
    runs-on: ubuntu-latest
    steps:
      - uses: actions/checkout@v4
      - run: make release
",
  "CONTRIBUTING.md" = "# Contributing\n\nOpen an issue before you start on a large change.\n",
  ".lintr" = "linters: linters_with_defaults(line_length_linter(100))\n"
)

example_github <- function() {
  ci <- example_files[["workflows/ci.yml"]]
  fake_github(orgs = "my-org", repos = list(
    # Behind on both files
    "my-org/api-auth" = list(files = list(
      ".github/workflows/ci.yml" = sub("checkout@v4", "checkout@v2", ci),
      ".lintr" = "linters: linters_with_defaults(line_length_linter(80))\n"
    )),
    # Has neither
    "my-org/api-billing" = list(),
    # Up to date
    "my-org/api-cart" = list(private = TRUE, files = list(
      ".github/workflows/ci.yml" = ci,
      ".lintr" = example_files[[".lintr"]]
    )),
    # Can't be changed any more
    "my-org/api-legacy" = list(archived = TRUE, default_branch = "master", files = list(
      ".github/workflows/ci.yml" = sub("ubuntu-latest", "ubuntu-18.04", ci)
    )),
    "my-org/website" = list()
  ))
}

# Writes the files above, unless that would replace one of yours
example_templates <- function(dir = "templates") {
  paths <- file.path(dir, names(example_files))
  contents <- lapply(example_files, charToRaw)

  for (i in which(file.exists(paths))) {
    if (!identical(readBin(paths[i], "raw", file.size(paths[i])), contents[[i]])) {
      stop("There is another ", paths[i], " here already. Start in an empty folder.")
    }
  }
  for (i in seq_along(paths)) {
    dir.create(dirname(paths[i]), recursive = TRUE, showWarnings = FALSE)
    writeBin(contents[[i]], paths[i])
  }
  invisible(dir)
}

# The pretend GitHub itself --------------------------------------------------

# user:  who is signed in, or NULL for nobody
# orgs:  organizations that user belongs to
# repos: a named list, "owner/name" = list(...), where each repository can set
#        files (path = text or raw bytes), default_branch, private, archived,
#        read_only, collaborator, and branches (name = list of files)
fake_github <- function(user = "octocat", orgs = character(), repos = list()) {
  db <- new.env()
  db$commits <- 0
  db$accept <- ""
  db$log <- character()
  db$failures <- list()
  db$blobs <- list()
  db$trees <- list()

  new_commit <- function(files) {
    db$commits <- db$commits + 1
    sha <- cli::hash_sha1(paste("commit", db$commits))
    db$trees[[sha]] <- files
    sha
  }

  store <- function(content) {
    raw <- if (is.raw(content)) content else charToRaw(enc2utf8(content))
    sha <- cli::hash_raw_sha1(c(charToRaw(paste("blob", length(raw))), as.raw(0), raw))
    db$blobs[[sha]] <- raw
    sha
  }

  db$repos <- lapply(repos, function(spec) {
    repo <- utils::modifyList(
      list(default_branch = "main", private = FALSE, archived = FALSE,
           read_only = FALSE, collaborator = FALSE, pulls = list()),
      spec[setdiff(names(spec), c("files", "branches"))]
    )
    trees <- c(stats::setNames(list(spec$files), repo$default_branch), spec$branches)
    trees <- lapply(trees, function(files) lapply(files, store))
    first <- new_commit(trees[[1]])
    repo$branches <- lapply(trees, function(files) {
      same <- identical(files, trees[[1]])
      list(files = files, commits = c(first, if (!same) new_commit(files)))
    })
    repo
  })

  # Replies ------------------------------------------------------------------

  reply <- function(body, status = 200, headers = list()) {
    httr2::response_json(status_code = status, headers = headers, body = body)
  }

  problem <- function(status, message, detail = NULL) {
    body <- list(message = message, status = as.character(status))
    if (!is.null(detail)) {
      body$errors <- list(list(resource = "PullRequest", code = "custom", message = detail))
    }
    reply(body, status)
  }

  not_found <- function() problem(404, "Not Found")

  # One page of a list, with the Link header that says whether more follow
  page_of <- function(items, params, path) {
    size <- min(as.numeric(params$per_page %||% 30), 100)
    page <- as.numeric(params$page %||% 1)
    last <- max(1, ceiling(length(items) / size))
    here <- seq_along(items) > (page - 1) * size & seq_along(items) <= page * size

    params$page <- NULL
    query <- paste0(names(params), "=", vapply(params, utils::URLencode, "", reserved = TRUE), collapse = "&")
    link <- function(page, rel) {
      sprintf('<https://api.github.com%s?%s&page=%d>; rel="%s"', path, query, page, rel)
    }
    headers <- if (page < last) {
      list(Link = paste(link(page + 1, "next"), link(last, "last"), sep = ", "))
    } else {
      list()
    }
    reply(unname(items[here]), headers = headers)
  }

  # What the signed-in user may see and do ------------------------------------

  owner_of <- function(name) sub("/.*", "", name)

  visible <- function(name) {
    repo <- db$repos[[name]]
    !is.null(repo) &&
      (!repo$private || (!is.null(user) && (owner_of(name) %in% c(user, orgs) || repo$collaborator)))
  }

  write_problem <- function(name) {
    repo <- db$repos[[name]]
    if (is.null(user) || !visible(name)) return(not_found())
    if (repo$archived) return(problem(403, "Repository was archived so is read-only."))
    if (repo$read_only) return(problem(403, "Resource not accessible by personal access token"))
    NULL
  }

  repo_json <- function(name) {
    repo <- db$repos[[name]]
    list(name = sub(".*/", "", name), full_name = name,
         default_branch = repo$default_branch, private = repo$private, archived = repo$archived)
  }

  # By name, or newest first, where the last in the list is the newest
  repos_where <- function(keep, by = "full_name") {
    all <- as.character(Filter(visible, names(db$repos)))
    all <- if (by == "full_name") sort(all, method = "radix") else rev(all)
    lapply(all[vapply(all, function(name) keep(name, db$repos[[name]]), logical(1))], repo_json)
  }

  last_commit <- function(name, branch) utils::tail(db$repos[[name]]$branches[[branch]]$commits, 1)

  # The head of an open pull request moves along with its branch
  pull_json <- function(name, pull) {
    list(number = pull$number, state = pull$state, title = pull$title, body = pull$body,
         html_url = sprintf("https://github.com/%s/pull/%d", name, pull$number),
         merged_at = pull$merged_at %||% NA,
         head = list(ref = pull$head, sha = pull$head_sha %||% last_commit(name, pull$head)),
         base = list(ref = pull$base))
  }

  # Accounts and lists --------------------------------------------------------

  # GitHub ignores case in account names. This returns the name as registered.
  account <- function(login) {
    known <- unique(c(user, orgs, owner_of(names(db$repos))))
    known[match(tolower(login), tolower(known))]
  }

  get_user <- function(params, path) {
    if (is.null(user)) problem(401, "Requires authentication") else reply(list(login = user, type = "User"))
  }

  get_user_orgs <- function(params, path) {
    if (is.null(user)) return(problem(401, "Requires authentication"))
    page_of(lapply(orgs, function(org) {
      list(login = org, url = paste0("https://api.github.com/orgs/", org))
    }), params, path)
  }

  get_user_repos <- function(params, path) {
    if (is.null(user)) return(problem(401, "Requires authentication"))
    how <- strsplit(params$affiliation %||% "owner,collaborator,organization_member", ",")[[1]]
    what <- params$visibility %||% "all"
    page_of(repos_where(function(name, repo) {
      mine <- c(owner = owner_of(name) == user, collaborator = repo$collaborator,
                organization_member = owner_of(name) %in% orgs)
      any(mine[how]) && (what == "all" || repo$private == (what == "private"))
    }), params, path)
  }

  get_account <- function(params, path, login) {
    login <- account(login)
    if (is.na(login)) return(not_found())
    reply(list(login = login, type = if (login %in% orgs) "Organization" else "User"))
  }

  get_account_repos <- function(params, path, login) {
    login <- account(login)
    if (is.na(login)) return(not_found())
    page_of(repos_where(function(name, repo) owner_of(name) == login && !repo$private), params, path)
  }

  get_org_repos <- function(params, path, org) {
    org <- account(org)
    if (!org %in% orgs) return(not_found())
    what <- params$type %||% "all"
    page_of(repos_where(function(name, repo) {
      owner_of(name) == org && (!what %in% c("public", "private") || repo$private == (what == "private"))
    }, by = params$sort %||% "created"), params, path)
  }

  get_repo <- function(params, path, name) {
    if (visible(name)) reply(repo_json(name)) else not_found()
  }

  # Files ----------------------------------------------------------------------

  get_contents <- function(params, path, name, file) {
    if (!visible(name)) return(not_found())
    repo <- db$repos[[name]]
    ref <- params$ref %||% repo$default_branch
    branch <- repo$branches[[ref]]
    if (is.null(branch)) return(problem(404, paste("No commit found for the ref", ref)))

    # With this media type a directory is an object too, and files above 1 MB
    # are allowed, but come without their content
    object <- grepl("github.object", db$accept, fixed = TRUE)

    paths <- as.character(names(branch$files))
    inside <- paths[startsWith(paths, paste0(sub("/$", "", file), "/"))]
    if (length(inside) > 0) {
      entries <- lapply(inside, function(path) list(type = "file", path = path))
      return(reply(if (object) list(type = "dir", path = file, entries = entries) else entries))
    }
    sha <- branch$files[[file]]
    if (is.null(sha)) return(not_found())

    raw <- db$blobs[[sha]]
    large <- length(raw) > 1024^2
    if (large && !object) return(problem(403, "This API returns blobs up to 1 MB in size."))
    reply(list(
      type = "file", path = file, sha = sha, size = length(raw),
      encoding = if (large) "none" else "base64",
      content = if (large || length(raw) == 0) "" else base64enc::base64encode(raw, 60, "\n")
    ))
  }

  put_contents <- function(params, path, name, file) {
    refused <- write_problem(name)
    if (!is.null(refused)) return(refused)
    if (!is.character(params$content) || length(params$content) != 1) {
      return(problem(422, "Invalid request.\n\nFor 'properties/content', [] is not a string."))
    }
    on <- params$branch %||% db$repos[[name]]$default_branch
    branch <- db$repos[[name]]$branches[[on]]
    if (is.null(branch)) return(problem(404, sprintf("Branch %s not found", on)))

    old <- branch$files[[file]]
    if (!is.null(old) && is.null(params$sha)) {
      return(problem(422, "Invalid request.\n\n\"sha\" wasn't supplied."))
    }
    if (!identical(old, params$sha)) {
      return(problem(409, sprintf("%s does not match %s", file, params$sha)))
    }

    branch$files[[file]] <- store(base64enc::base64decode(params$content))
    commit <- new_commit(branch$files)
    branch$commits <- c(branch$commits, commit)
    db$repos[[name]]$branches[[on]] <- branch
    reply(list(content = list(path = file, sha = branch$files[[file]]),
               commit = list(sha = commit, message = params$message)),
          status = if (is.null(old)) 201 else 200)
  }

  get_blob <- function(params, path, name, sha) {
    if (!visible(name) || is.null(db$blobs[[sha]])) return(not_found())
    reply(list(sha = sha, encoding = "base64", content = base64enc::base64encode(db$blobs[[sha]], 60, "\n")))
  }

  # Branches and pull requests -------------------------------------------------

  get_ref <- function(params, path, name, branch) {
    commits <- if (visible(name)) db$repos[[name]]$branches[[branch]]$commits
    if (is.null(commits)) return(not_found())
    reply(list(ref = paste0("refs/heads/", branch), object = list(type = "commit", sha = commits[length(commits)])))
  }

  post_ref <- function(params, path, name) {
    refused <- write_problem(name)
    if (!is.null(refused)) return(refused)
    branch <- sub("^refs/heads/", "", params$ref)
    branches <- db$repos[[name]]$branches
    if (!is.null(branches[[branch]])) return(problem(422, "Reference already exists"))
    from <- Filter(function(b) identical(b$commits[length(b$commits)], params$sha), branches)
    if (length(from) == 0) return(problem(422, "Object does not exist"))
    db$repos[[name]]$branches[[branch]] <- from[[1]]
    reply(list(ref = params$ref, object = list(type = "commit", sha = params$sha)), 201)
  }

  get_pulls <- function(params, path, name) {
    if (!visible(name)) return(not_found())
    state <- params$state %||% "open"
    found <- Filter(function(pull) {
      (state == "all" || pull$state == state) &&
        (is.null(params$head) || params$head == paste0(owner_of(name), ":", pull$head)) &&
        (is.null(params$base) || params$base == pull$base)
    }, db$repos[[name]]$pulls)
    page_of(lapply(rev(found), function(pull) pull_json(name, pull)), params, path)
  }

  post_pull <- function(params, path, name) {
    refused <- write_problem(name)
    if (!is.null(refused)) return(refused)
    repo <- db$repos[[name]]
    invalid <- function(detail) problem(422, "Validation Failed", detail)
    if (is.null(repo$branches[[params$base]])) return(invalid("base is invalid"))
    if (is.null(repo$branches[[params$head]])) return(invalid("head is invalid"))
    if (all(repo$branches[[params$head]]$commits %in% repo$branches[[params$base]]$commits)) {
      return(invalid(sprintf("No commits between %s and %s", params$base, params$head)))
    }
    if (any(vapply(repo$pulls, function(p) p$state == "open" && p$head == params$head && p$base == params$base, NA))) {
      return(invalid(sprintf("A pull request already exists for %s:%s.", owner_of(name), params$head)))
    }
    pull <- list(number = length(repo$pulls) + 1L, state = "open", title = params$title,
                 body = params$body, head = params$head, base = params$base)
    db$repos[[name]]$pulls <- c(repo$pulls, list(pull))
    reply(pull_json(name, pull), 201)
  }

  # Routing --------------------------------------------------------------------

  repo <- "^/repos/([^/]+/[^/]+)"
  routes <- list(
    list("GET", "^/user$", get_user),
    list("GET", "^/user/orgs$", get_user_orgs),
    list("GET", "^/user/repos$", get_user_repos),
    list("GET", "^/users/([^/]+)$", get_account),
    list("GET", "^/users/([^/]+)/repos$", get_account_repos),
    list("GET", "^/orgs/([^/]+)/repos$", get_org_repos),
    list("GET", paste0(repo, "$"), get_repo),
    list("GET", paste0(repo, "/contents/(.+)$"), get_contents),
    list("PUT", paste0(repo, "/contents/(.+)$"), put_contents),
    list("GET", paste0(repo, "/git/blobs/(.+)$"), get_blob),
    list("GET", paste0(repo, "/git/ref/heads/(.+)$"), get_ref),
    list("POST", paste0(repo, "/git/refs$"), post_ref),
    list("GET", paste0(repo, "/pulls$"), get_pulls),
    list("POST", paste0(repo, "/pulls$"), post_pull)
  )

  respond <- function(req) {
    db$accept <- req$headers$Accept %||% ""
    # As on the wire: everything after # is dropped, the rest is decoded
    url <- httr2::url_parse(sub("#.*", "", req$url))
    path <- utils::URLdecode(sub("^https?://[^/]+", "", sub("[?].*", "", sub("#.*", "", req$url))))
    params <- if (req$method == "GET") url$query else req$body$data
    call <- paste(req$method, path)
    db$log <- c(db$log, call)

    for (i in seq_along(db$failures)) {
      failure <- db$failures[[i]]
      if (failure$times > 0 && grepl(failure$pattern, call)) {
        db$failures[[i]]$times <- failure$times - 1
        return(problem(failure$status, failure$message))
      }
    }
    for (route in routes) {
      if (route[[1]] == req$method && grepl(route[[2]], path)) {
        parts <- regmatches(path, regexec(route[[2]], path))[[1]][-1]
        return(do.call(route[[3]], c(list(params, path), as.list(parts))))
      }
    }
    stop("The pretend GitHub has no answer for: ", call)
  }

  # What a test or an article can look at afterwards ---------------------------

  list(
    respond = respond,

    # The bytes of a file, or NULL when it isn't there
    file = function(name, path, branch = db$repos[[name]]$default_branch) {
      sha <- db$repos[[name]]$branches[[branch]]$files[[path]]
      if (!is.null(sha)) db$blobs[[sha]]
    },
    branches = function(name) names(db$repos[[name]]$branches),
    pulls = function(name) db$repos[[name]]$pulls,

    # Every request so far, and only those that change something
    requests = function() db$log,
    writes = function() grep("^GET ", db$log, value = TRUE, invert = TRUE),

    # Make matching requests fail, for example fail("^PUT .*/b.R$", 409, "conflict")
    fail = function(pattern, status, message, times = Inf) {
      db$failures <- c(db$failures, list(list(pattern = pattern, status = status, message = message, times = times)))
      invisible()
    },

    # Close a pull request without merging it, leaving its branch behind
    close = function(name, number) {
      pull <- db$repos[[name]]$pulls[[number]]
      db$repos[[name]]$pulls[[number]]$head_sha <- last_commit(name, pull$head)
      db$repos[[name]]$pulls[[number]]$state <- "closed"
      invisible()
    },

    # Merge a pull request. Squashing makes one new commit out of the branch, so
    # its own commits never become part of the base.
    merge = function(name, number, squash = TRUE, delete_branch = FALSE) {
      repo <- db$repos[[name]]
      pull <- repo$pulls[[number]]
      base <- repo$branches[[pull$base]]
      head <- repo$branches[[pull$head]]

      start <- db$trees[[utils::tail(intersect(base$commits, head$commits), 1)]]
      for (path in names(head$files)) {
        new <- head$files[[path]]
        if (identical(new, start[[path]]) || identical(new, base$files[[path]])) next
        if (!identical(base$files[[path]], start[[path]])) stop("Merge conflict in ", path)
        base$files[[path]] <- new
      }
      commits <- if (squash) base$commits else union(base$commits, head$commits)
      base$commits <- c(commits, new_commit(base$files))

      repo$pulls[[number]]$head_sha <- last_commit(name, pull$head)
      repo$pulls[[number]]$state <- "closed"
      repo$pulls[[number]]$merged_at <- "2025-01-01T00:00:00Z"
      repo$branches[[pull$base]] <- base
      if (delete_branch) repo$branches[[pull$head]] <- NULL
      db$repos[[name]] <- repo
      invisible()
    }
  )
}

`%||%` <- function(x, y) if (is.null(x)) y else x
