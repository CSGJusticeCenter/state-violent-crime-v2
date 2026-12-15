## render 51 state violent crime pages, 51 state backlog pages, the US page and
## the agency-level page, the handout charts page and the nibrs relationship page
## to _site for netlify deploy
## Rscript R/02-render-site.R NY IL US AGENCY HANDOUT NIBRS BACKLOG-NY renders only those pages, for testing

source("R/site-checks.R")

n_parallel <- 4

# a page that fails is retried once; a real error fails both times
max_attempts <- 2

backlog_qmd    <- "state-backlog-viz-only.qmd"
backlog_prefix <- "state-backlog-viz-only"

agency_qmd <- "index-agency-level-analysis.qmd"
handout_qmd <- "handout-charts.qmd"
nibrs_qmd <- "analysis/nibrs_solve_rate/nibrs-solve-rate-explore.qmd"

# the handout page saves each chart as a self-contained widget here
widget_dir <- "exports/html_widgets"

state_pages <- c(state.abb, "DC")
all_pages <- c("US", "AGENCY", "HANDOUT", "NIBRS", state_pages, paste0("BACKLOG-", state_pages))
pages <- unique(toupper(commandArgs(trailingOnly = TRUE)))
if (length(pages) == 0) {
  pages <- all_pages
}

unknown_pages <- setdiff(pages, all_pages)
if (length(unknown_pages) > 0) {
  stop("Unknown pages: ", toString(unknown_pages), call. = FALSE)
}

# settings for the R processes each render starts
# RENV_PROJECT points renv in each slot at this project's library
# renv's lockfile check adds ~2.5 s per page, and its sandbox lock stalls
# parallel renders for up to 5 minutes
render_env <- c(
  "current",
  RENV_PROJECT = normalizePath("."),
  RENV_CONFIG_SYNCHRONIZED_CHECK = "FALSE",
  RENV_CONFIG_SANDBOX_ENABLED = "FALSE"
)

# Quarto stages widget libraries in the project's libs/ folder mid-render,
# so parallel renders each need their own copy of the project
# slots copy everything except git, renv, build output and archived files
make_slot <- function() {
  dir <- tempfile("render-slot-")
  dir.create(dir)

  entries <- list.files(all.files = TRUE, no.. = TRUE)
  skip <- grepl("^\\.|^_site$|^_archive$|^renv$|^libs$|_files$", entries)
  file.copy(entries[!skip], dir, recursive = TRUE)

  writeLines(
    'source(file.path(Sys.getenv("RENV_PROJECT"), "renv/activate.R"))',
    file.path(dir, ".Rprofile")
  )
  dir
}

# start a quarto render process for one page in a free slot
start_render <- function(page, slot) {
  args <- if (page == "US") {
    c("render", "index.qmd", "--output", "index.html")
  } else if (page == "AGENCY") {
    c("render", agency_qmd, "--output", sub("\\.qmd$", ".html", agency_qmd))
  } else if (page == "HANDOUT") {
    c("render", handout_qmd, "--output", sub("\\.qmd$", ".html", handout_qmd))
  } else if (page == "NIBRS") {
    # --output on a page in a subfolder makes quarto look for libs/ outside the project
    c("render", nibrs_qmd)
  } else if (startsWith(page, "BACKLOG-")) {
    abb <- sub("^BACKLOG-", "", page)
    c(
      "render", backlog_qmd,
      "-P", paste0("state:", abb),
      "--output", paste0(backlog_prefix, "-", tolower(abb), ".html")
    )
  } else {
    c(
      "render", "state-viol-crime.qmd",
      "-P", paste0("state:", page),
      "--output", paste0("state-viol-crime-", tolower(page), ".html")
    )
  }

  log <- tempfile(paste0("render-", page, "-"), fileext = ".log")

  list(
    page = page,
    slot = slot,
    log = log,
    start = Sys.time(),
    process = processx::process$new(
      quarto::quarto_path(), args,
      wd = slot, env = render_env,
      stdout = log, stderr = "2>&1",
      cleanup_tree = TRUE
    )
  )
}

# a failed render's exit status, last knitr chunk and Quarto output
# knitr progress lines are dropped except the last, which shows where it stopped
render_failure <- function(job, status) {
  log_lines <- readLines(job$log)
  progress <- grepl("^\\s*\\d+/\\d+", log_lines)
  last_chunk <- trimws(tail(log_lines[progress], 1))
  output <- log_lines[!progress & nzchar(trimws(log_lines))]

  paste(
    c(
      sprintf("%s page failed with exit status %s in %s", job$page, status, basename(job$slot)),
      if (length(last_chunk) > 0) paste("Last knitr progress:", last_chunk),
      "Quarto output:",
      output
    ),
    collapse = "\n"
  )
}

# render pages in parallel slots, merge their output into _site and return
# each page's render time
# on any exit, including errors and interrupts, running renders are killed
# and slots are removed
render_pages <- function(pages) {
  slots <- purrr::map_chr(seq_len(min(n_parallel, length(pages))), \(i) make_slot())
  running <- list()

  on.exit({
    purrr::walk(running, \(job) job$process$kill_tree())
    unlink(slots, recursive = TRUE)
  })

  queue <- pages
  attempts <- purrr::set_names(rep(0, length(pages)), pages)
  timings <- tibble::tibble(page = character(), secs = numeric())

  while (length(queue) > 0 || length(running) > 0) {
    free_slots <- setdiff(slots, purrr::map_chr(running, "slot"))

    while (length(free_slots) > 0 && length(queue) > 0) {
      running[[queue[1]]] <- start_render(queue[1], free_slots[1])
      attempts[queue[1]] <- attempts[queue[1]] + 1
      queue <- queue[-1]
      free_slots <- free_slots[-1]
    }

    Sys.sleep(0.2)

    for (job in running) {
      if (job$process$is_alive()) next

      running[[job$page]] <- NULL

      status <- job$process$get_exit_status()

      if (status != 0) {
        message(render_failure(job, status))

        if (attempts[job$page] < max_attempts) {
          message("Retrying ", job$page)
          queue <- c(job$page, queue)
          next
        }

        stop(job$page, " page failed to render ", max_attempts, " times", call. = FALSE)
      }

      # the widgets are saved in the page's slot; other slots hold old copies
      if (job$page == "HANDOUT") {
        widgets <- list.files(file.path(job$slot, widget_dir), pattern = "^chart-.*\\.html$", full.names = TRUE)
        if (length(widgets) == 0) stop("HANDOUT saved no widgets in ", widget_dir, call. = FALSE)
        dir.create(widget_dir, recursive = TRUE, showWarnings = FALSE)
        file.copy(widgets, widget_dir, overwrite = TRUE)
      }

      secs <- as.numeric(difftime(Sys.time(), job$start, units = "secs"))
      timings <- tibble::add_row(timings, page = job$page, secs = secs)
      message(sprintf("%s rendered in %.1f s (%d/%d)", job$page, secs, nrow(timings), length(pages)))
    }
  }

  dir.create("_site")
  purrr::walk(slots, \(slot) {
    file.copy(list.files(file.path(slot, "_site"), full.names = TRUE), "_site", recursive = TRUE, overwrite = TRUE)
  })

  timings
}

# start from an empty _site so old libs and pages don't get deployed
unlink("_site", recursive = TRUE)

run_start <- Sys.time()
timings <- render_pages(pages)
run_secs <- as.numeric(difftime(Sys.time(), run_start, units = "secs"))

message(sprintf(
  "Rendered %d pages in %.1f minutes, slowest %s at %.1f s",
  length(pages), run_secs / 60,
  timings$page[which.max(timings$secs)], max(timings$secs)
))

# copy css stylesheet site folder
file.copy(
  from = "styles.css",
  to = "_site/styles.css",
  overwrite = TRUE
)

# copy csg logo to site folder; pages and chart exports load img/csgjc-logo.png
file.copy(
  from = "img/",
  to = "_site/",
  recursive = TRUE,
  overwrite = TRUE
)

# copy fonts to site folder
file.copy(
  from = "fonts/",
  to = "_site/",
  recursive = TRUE,
  overwrite = TRUE
)

# flag NA, NaN and Inf in page text; chart and table contents are not checked
bad_values <- list.files("_site", pattern = "\\.html$", full.names = TRUE) |>
  purrr::map(find_bad_values) |>
  purrr::list_rbind()

if (nrow(bad_values) > 0) {
  print(bad_values, n = Inf)
  warning(nrow(bad_values), " NA, NaN or Inf values found in page text", call. = FALSE)
}
