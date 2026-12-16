## upload the rendered _site folder to netlify
## with no argument: on main this updates the live site and deletes previews of
## branches that no longer exist on github; on any other branch it makes a preview
## with a target named in extra_sites, e.g. Rscript R/03-deploy-site.R update-2026,
## it replaces that site from any branch and deletes nothing, leaving out the
## pages its drop pattern matches and putting a password on its protect paths.
## a site with site_password set must have netlify's site-wide password turned on

netlify_site <- "csg-state-violent-crime"
netlify_site_id <- "73896f77-5251-423c-9da5-c47f6603905f"

# separate sites for updates the team reviews while the live site stays as is
extra_sites <- list(
  "update-2026" = list(
    site = "csg-state-violent-crime-update-2026",  # 75fb88b6-47c2-4754-97cb-d4622e337f56
    drop = "^state-backlog-viz-only-",
    ### netlify also serves each page without .html
    protect = c("/index-agency-level-analysis.html", "/index-agency-level-analysis",
                "/analysis/nibrs_solve_rate/*")
  ),
  # draft pages, behind a password-only box that covers the whole site
  "exploration" = list(
    site = "csg-state-violent-crime-exploration",
    site_id = "db380c91-01db-4c44-aad0-5d6967db54f6",
    drop = "^state-backlog-viz-only-",
    site_password = TRUE
  )
)

# one line, user:password, for the protect paths; git-ignored
deploy_password_file <- ".deploy-password"

target <- commandArgs(trailingOnly = TRUE)
if (length(target) > 1 || (length(target) == 1 && !target %in% names(extra_sites))) {
  stop("Unknown target: ", paste(target, collapse = " "),
       ". Use one of ", paste(names(extra_sites), collapse = ", "), ", or none.")
}

# netlify is a .cmd shim on windows, which needs cmd to run it
netlify <- function(args, ...) {
  if (.Platform$OS.type == "windows") {
    system2("cmd", c("/c", "netlify", args), ...)
  } else {
    system2("netlify", args, ...)
  }
}

# call a netlify api method and parse the json it returns
netlify_api <- function(method, data) {
  data_json <- gsub('"', '\\\\"', jsonlite::toJSON(data, auto_unbox = TRUE))
  out <- netlify(c("api", method, "--data", paste0('"', data_json, '"')), stdout = TRUE)
  if (!is.null(attr(out, "status"))) stop("netlify api ", method, " failed")
  jsonlite::fromJSON(paste(out, collapse = "\n"))
}

branch_alias <- function(branch) gsub("[^a-z0-9]+", "-", tolower(branch))

# delete branch and pull request previews whose branch is gone from github
delete_stale_previews <- function() {
  remote_heads <- system2("git", c("ls-remote", "--heads", "origin"), stdout = TRUE)
  remote_branches <- sub(".*refs/heads/", "", remote_heads)
  live_branches <- c(remote_branches, branch_alias(remote_branches))

  deploys <- list()
  page <- 1
  repeat {
    batch <- netlify_api(
      "listSiteDeploys",
      list(site_id = netlify_site_id, page = page, per_page = 100)
    )
    if (length(batch) == 0) break
    deploys[[page]] <- batch[c("id", "context", "branch")]
    if (nrow(batch) < 100) break
    page <- page + 1
  }
  deploys <- do.call(rbind, deploys)

  stale <- deploys[
    deploys$context %in% c("branch-deploy", "deploy-preview") &
      !deploys$branch %in% live_branches, ]

  if (nrow(stale) == 0) {
    message("No stale previews to delete")
    return(invisible())
  }

  for (i in seq_len(nrow(stale))) {
    message("Deleting ", stale$context[i], " for ", stale$branch[i], " (", stale$id[i], ")")
    netlify_api("deleteDeploy", list(deploy_id = stale$id[i]))
  }
}

# netlify replaces the whole site on each deploy, so a missing page would go
# offline. stop unless the US page, the agency-level page, the handout charts
# page, the nibrs relationship page and every state page of each type are present.
page_prefixes <- c("state-viol-crime", "state-backlog-viz-only")
abbs <- tolower(c(state.abb, "DC"))

expected_pages <- c(
  "index.html",
  "index-agency-level-analysis.html",
  "handout-charts.html",
  "analysis/nibrs_solve_rate/nibrs-solve-rate-explore.html",
  unlist(lapply(page_prefixes, \(p) paste0(p, "-", abbs, ".html")))
)

missing_pages <- expected_pages[!file.exists(file.path("_site", expected_pages))]

if (length(missing_pages) > 0) {
  stop(
    "_site is missing ", length(missing_pages), " page(s): ",
    paste(missing_pages, collapse = ", "),
    "\nRun R/02-render-site.R before deploying."
  )
}

branch <- system2("git", c("branch", "--show-current"), stdout = TRUE)
commit <- system2("git", c("rev-parse", "--short", "HEAD"), stdout = TRUE)
is_main <- identical(branch, "main") && length(target) == 0
site <- if (length(target) == 1) extra_sites[[target]]$site else netlify_site
deploy_dir <- "_site"

# a copy of _site without the dropped pages, with a _headers file that netlify
# reads and doesn't serve when the site has protect paths
if (length(target) == 1) {
  spec <- extra_sites[[target]]
  if (isTRUE(spec$site_password)) {
    site_info <- netlify_api("getSite", list(site_id = spec$site_id))
    if (!isTRUE(site_info$has_password) || !identical(site_info$password_context, "all")) {
      stop("Turn on the Netlify password for all deploys of ", spec$site, " before deploying")
    }
  }

  deploy_dir <- file.path(tempdir(), "site")
  unlink(deploy_dir, recursive = TRUE)
  dir.create(deploy_dir)
  file.copy(list.files("_site", full.names = TRUE), deploy_dir, recursive = TRUE)
  file.remove(list.files(deploy_dir, pattern = spec$drop, full.names = TRUE))

  if (length(spec$protect) > 0) {
    if (!file.exists(deploy_password_file)) {
      stop("Put user:password on one line in ", deploy_password_file, " before deploying ", target)
    }
    login <- trimws(readLines(deploy_password_file, n = 1, warn = FALSE))
    if (!grepl("^[^:]+:.+$", login)) stop(deploy_password_file, " must hold user:password")
    writeLines(paste0(spec$protect, "\n  Basic-Auth: ", login), file.path(deploy_dir, "_headers"))
  }
}

deploy_args <- c(
  "deploy",
  paste0("--dir=", deploy_dir),
  "--no-build",
  paste0("--site=", site),
  paste0("--message=\"", branch, " ", commit, "\"")
)

# previews get a stable url per branch: <alias>--csg-state-violent-crime.netlify.app
if (is_main || length(target) == 1) {
  deploy_args <- c(deploy_args, "--prod")
} else {
  deploy_args <- c(deploy_args, paste0("--alias=", branch_alias(branch)))
}

status <- netlify(deploy_args)

if (status != 0) stop("netlify deploy failed with status ", status)

if (is_main) delete_stale_previews()
