### shared setup, data readers and chart helpers for
### analysis/marshall_requests/marshall-ncsl-main-presentation.qmd
### sourced from the project root, after R/page-data.R and R/cde-api.R

### where this request keeps its inputs and outputs
marshall_dir <- "analysis/marshall_requests"
marshall_data_dir <- file.path(marshall_dir, "data")
marshall_png_dir <- file.path(marshall_dir, "png")

### site look: gt america, transparent background, site_colors from R/page-data.R
chart_font <- "GT America"
if (!chart_font %in% systemfonts::system_fonts()$family) stop(chart_font, " is not installed")

### the 20-year window most slides use
first_year <- 2005

### paths -----------------------------------------------------------------------

### data snapshot project and 50 states, 1 goal files sit outside the data library
snapshot_path <- function(...) {
  file.path(csgjcr::csg_sp_path(), "Data_Action_Justice_Data_Snapshots", ...)
}

recidivism_path <- function() {
  file.path(
    csgjcr::csg_sp_path(), "z_ARCHIVE", "50 State Revocations Project",
    "State Recidivism Compendium", "data for analysis", "2026_50_state_1_goal_long_update.csv"
  )
}

### a drop-in csv someone adds by hand; NULL when it isn't there yet, and a loud
### stop when its columns don't match what the slide needs
read_drop_in <- function(file, cols) {
  path <- file.path(marshall_data_dir, file)
  if (!file.exists(path)) return(NULL)
  df <- read_csv(path, show_col_types = FALSE)
  missing <- setdiff(cols, names(df))
  if (length(missing) > 0) {
    stop(file, " needs these columns: ", paste(cols, collapse = ", "),
         " (missing ", paste(missing, collapse = ", "), ")", call. = FALSE)
  }
  df
}

### chart look ------------------------------------------------------------------

### same theme as R/05-export-backlog-pngs.R, pulled into one function
theme_slide <- function(base_size = 10) {
  theme_minimal(base_family = chart_font, base_size = base_size) +
    theme(
      plot.background = element_rect(fill = "transparent", color = NA),
      panel.background = element_rect(fill = "transparent", color = NA),
      legend.background = element_rect(fill = "transparent", color = NA),
      panel.grid.minor = element_blank(),
      panel.grid.major.x = element_blank(),
      panel.grid.major.y = element_line(color = site_colors[["grid"]], linewidth = 0.4),
      axis.line.x = element_line(color = site_colors[["baseline"]], linewidth = 0.4),
      axis.ticks.x = element_line(color = site_colors[["baseline"]], linewidth = 0.4),
      axis.text = element_text(color = site_colors[["muted"]], size = 10),
      plot.title = element_text(color = site_colors[["text"]], face = "bold", size = 16.5, margin = margin(b = 6)),
      plot.subtitle = element_text(color = site_colors[["muted"]], size = 11, margin = margin(b = 12)),
      plot.title.position = "plot",
      plot.caption = element_text(color = site_colors[["muted"]], size = 9, hjust = 0, lineheight = 1.15,
                                  margin = margin(t = 12)),
      plot.caption.position = "plot",
      strip.text = element_text(color = site_colors[["text"]], face = "bold", size = 11.5, hjust = 0),
      legend.position = "none",
      ### room on the right for line names
      plot.margin = margin(14, 90, 10, 14)
    )
}

### every line chart's y axis: not from zero, padded above and below so the
### change shows with room for labels. bar and area charts keep a zero baseline
line_y_expand <- expansion(mult = c(0.4, 0.4))

### bar and area charts' y axis: from zero to the first gridline at or above
### max_value, so the axis never ends below the data
zero_y_scale <- function(max_value, labels = comma, top = 0.04) {
  breaks <- pretty(c(0, max_value))
  scale_y_continuous(labels = labels, breaks = breaks, limits = c(0, max(breaks)),
                     expand = expansion(mult = c(0, top)))
}

### backlog charts' y axis, as on the site: zero_y_scale()'s breaks, with a bold
### "?" at the baseline, since the backlog from earlier years is unknown, and
### +1M, +2M above it
backlog_y_scale <- function(max_value, top = 0.04) {
  compact <- label_number(scale_cut = cut_short_scale())
  zero_y_scale(max_value, labels = \(x) if_else(x == 0, "?", paste0("+", compact(x))), top = top)
}

### the "?" in bold text color, for the same max_value; goes after theme_slide(),
### which would replace it. ggtext's element_markdown() doesn't style axis labels
### under ggplot2 4, so this uses per-label element_text(), which ggplot2 warns
### is unsupported
backlog_axis_theme <- function(max_value) {
  zero <- pretty(c(0, max_value)) == 0
  suppressWarnings(theme(axis.text.y = element_text(
    face = if_else(zero, "bold", "plain"),
    color = if_else(zero, site_colors[["text"]], site_colors[["muted"]])
  )))
}

### the site's "not starting at zero" note: text starting at x, centered on y,
### in data units, with a dashed line from just under the text (line_top, a bit
### right of x) down to line_bottom at x
not_zero_note <- function(first_year, x, y, line_top, line_bottom, width = unit(1.9 * label_scale, "inch")) {
  note <- tibble(
    x = x, y = y,
    label = paste0("**Not starting at zero:** added on top of unsolved crimes before ", first_year, ".")
  )
  list(
    ggtext::geom_textbox(data = note, aes(x, y, label = label), inherit.aes = FALSE,
                         family = chart_font, size = 3.6 * label_scale, color = site_colors[["text"]],
                         fill = NA, box.colour = NA, hjust = 0, vjust = 0.5, halign = 0,
                         width = width, box.padding = unit(c(2, 2, 2, 2), "pt")),
    annotate("segment", x = x + 0.1, xend = x, y = line_top, yend = line_bottom, linetype = "22",
             linewidth = 0.5, color = site_colors[["text"]])
  )
}

### labels like 1.31M, 563K, 25.3K or 840, same as the site
compact_label <- function(x) {
  case_when(
    abs(x) >= 1e6 ~ sprintf("%.2fM", x / 1e6),
    abs(x) >= 1e5 ~ sprintf("%.0fK", x / 1e3),
    abs(x) >= 1e3 ~ sprintf("%.1fK", x / 1e3),
    .default = sprintf("%.0f", x)
  )
}

### big counts short (1.31M, 563K), rates and small counts in full (3,911)
count_or_rate <- function(x) if_else(abs(x) >= 1e5, compact_label(x), comma(round(x)))

pct_change <- function(from, to) 100 * (to - from) / from

### "-48%" or "+12%"
pct_label <- function(x) paste0(if_else(x > 0, "+", ""), round(x), "%")

### every on-chart label's size is multiplied by label_scale. a deck raises it
### after sourcing this file for larger labels on slides
label_scale <- 1

### text geoms need the chart font spelled out each time
slide_text <- function(..., size = 3.88) geom_text(family = chart_font, size = size * label_scale, ...)

### chart caption from plain sentences: notes wrap to the chart width, and the
### source always gets its own line, so the qmd can list sentences one per line
slide_caption <- function(..., source, width = 170) {
  notes <- paste(c(...), collapse = " ")
  lines <- c(if (nzchar(notes)) str_wrap(notes, width), str_wrap(paste("Source:", source), width))
  paste(lines, collapse = "\n")
}

### line + points + a bold name at the right end, the site's way of skipping legends
### df needs year, value and series; colors is a named vector by series
labeled_lines <- function(df, colors, label_df = NULL, digits_fn = compact_label, linetypes = NULL,
                          nudge_x = 0.5) {
  ends <- df |>
    filter(!is.na(value)) |>
    group_by(series) |>
    slice_max(year, n = 1) |>
    ungroup()
  list(
    geom_line(aes(year, value, color = series, linetype = series), linewidth = 1.1, na.rm = TRUE),
    geom_point(aes(year, value, fill = series), shape = 21, size = 2.2, stroke = 0.7, color = "white", na.rm = TRUE),
    geom_text(data = ends, aes(year, value, label = series, color = series), hjust = 0, nudge_x = nudge_x,
              family = chart_font, fontface = "bold", size = 3.9 * label_scale),
    scale_color_manual(values = colors),
    scale_fill_manual(values = colors),
    scale_linetype_manual(values = linetypes %||% setNames(rep("solid", length(colors)), names(colors)))
  )
}

### series names with each line's change from its first to last year appended
### ("Parole violations: -25%"), named by the original series, for end labels
change_names <- function(df) {
  ends <- df |>
    filter(!is.na(value)) |>
    group_by(series) |>
    summarise(change = pct_change(value[which.min(year)], value[which.max(year)]))
  setNames(paste0(ends$series, ": ", pct_label(ends$change)), ends$series)
}

### value labels on the first and last points of each series
end_value_labels <- function(df, label_fn = compact_label, size = 3.4) {
  ends <- df |>
    filter(!is.na(value)) |>
    group_by(series) |>
    filter(year %in% range(year)) |>
    ungroup()
  geom_text(data = ends, aes(year, value, label = label_fn(value), color = series),
            vjust = -1.1, family = chart_font, size = size * label_scale)
}

### small multiples of single trend lines, one panel per measure, each on its own
### y axis padded by line_y_expand, with the first and last values labeled.
### df needs year, panel and value; colors is a named vector by panel. an NA
### value (like 2021) leaves a gap in the line
trend_panels <- function(df, colors, label_fn = count_or_rate, ncol = NULL, years = range(df$year),
                         first_below = character()) {
  df <- mutate(df, panel = factor(panel, levels = names(colors)))
  points <- filter(df, !is.na(value))
  ### first value sits above its point, last value to the right of its point,
  ### so neither lands on the line. a first value goes below its point when the
  ### line rises from it, or when its panel is in first_below
  firsts <- points |>
    group_by(panel) |>
    arrange(year, .by_group = TRUE) |>
    mutate(below = lead(value) > value | panel %in% first_below,
           vjust = if_else(below, 2, -1.2),
           ### shifted right, clear of the y axis labels
           hjust = 0.2) |>
    slice_min(year, n = 1) |>
    ungroup()
  lasts <- points |> group_by(panel) |> slice_max(year, n = 1) |> ungroup()
  ggplot(df, aes(year, value, color = panel)) +
    geom_line(linewidth = 1.1, na.rm = TRUE) +
    geom_point(aes(fill = panel), shape = 21, size = 2, stroke = 0.6, color = "white", na.rm = TRUE) +
    geom_text(data = firsts, aes(label = label_fn(value), vjust = vjust, hjust = hjust), family = chart_font,
              size = 3.4 * label_scale, fontface = "bold") +
    geom_text(data = lasts, aes(label = label_fn(value)), hjust = 0, nudge_x = 0.5, family = chart_font,
              size = 3.4 * label_scale, fontface = "bold") +
    facet_wrap(~panel, scales = "free_y", ncol = ncol) +
    scale_color_manual(values = colors) +
    scale_fill_manual(values = colors) +
    scale_x_continuous(breaks = seq(5 * ceiling(years[1] / 5), years[2], 5),
                       expand = expansion(add = c(1, 0.12 * diff(years) + 1))) +
    scale_y_continuous(labels = label_fn, expand = line_y_expand) +
    coord_cartesian(clip = "off") +
    labs(x = NULL, y = NULL) +
    theme_slide() +
    theme(plot.margin = margin(14, 24, 10, 14), panel.spacing.x = unit(2.2, "lines"))
}

### one place against another: a line per geo in each panel, each ending in a
### label with its last value and change since its first year. df needs year,
### value, geo and panel; colors is a named vector by geo. end labels in a panel
### are pushed apart when their values are close. change = "points" labels the
### change in percentage points, for values that are themselves percents
compare_panels <- function(df, colors, label_fn = count_or_rate, ncol = NULL, years = range(df$year),
                           breaks = seq(5 * ceiling(years[1] / 5), years[2], 5),
                           change = c("percent", "points"), label_gap = 0.2) {
  change <- match.arg(change)
  ### a change that rounds to zero reads "No change", not "0 pts" or "0%"
  change_label <- if (change == "points") {
    \(from, to) {
      d <- round(to - from)
      if_else(d == 0, "No change", paste0(if_else(d > 0, "+", ""), d, if_else(abs(d) == 1, " pt", " pts")))
    }
  } else {
    \(from, to) {
      p <- pct_change(from, to)
      if_else(round(p) == 0, "No change", pct_label(p))
    }
  }
  df <- mutate(df, geo = factor(geo, levels = names(colors)))
  ends <- df |>
    filter(!is.na(value)) |>
    arrange(year) |>
    group_by(panel, geo) |>
    summarise(year = last(year), change = change_label(first(value), last(value)), value = last(value),
              .groups = "drop_last") |>
    mutate(label = paste0(geo, ": ", label_fn(value), "\n", change),
           label_y = value)
  ### two labels closer than label_gap of the panel's range move apart around
  ### their middle; short panels need a larger share
  spread <- df |>
    filter(!is.na(value)) |>
    group_by(panel) |>
    summarise(gap = label_gap * label_scale * diff(range(value)), .groups = "drop")
  ends <- ends |>
    left_join(spread, by = "panel") |>
    arrange(value, .by_group = TRUE) |>
    mutate(label_y = if (n() == 2 && diff(value) < first(gap)) mean(value) + c(-1, 1) * first(gap) / 2 else value) |>
    ungroup()
  ggplot(df, aes(year, value, color = geo)) +
    geom_line(linewidth = 1.1, na.rm = TRUE) +
    geom_point(aes(fill = geo), shape = 21, size = 2, stroke = 0.6, color = "white", na.rm = TRUE) +
    geom_text(data = ends, aes(y = label_y, label = label), hjust = 0, nudge_x = 0.6, lineheight = 0.95,
              family = chart_font, fontface = "bold", size = 3.3 * label_scale) +
    facet_wrap(~panel, scales = "free_y", ncol = ncol) +
    scale_color_manual(values = colors) +
    scale_fill_manual(values = colors) +
    ### room on the right for the end labels, more when they are scaled up
    scale_x_continuous(breaks = breaks,
                       expand = expansion(add = c(1, (0.25 + 0.4 * (label_scale - 1)) * diff(years) + 1))) +
    scale_y_continuous(labels = label_fn, expand = line_y_expand) +
    coord_cartesian(clip = "off") +
    labs(x = NULL, y = NULL) +
    theme_slide() +
    theme(plot.margin = margin(14, 24 + 120 * (label_scale - 1), 10, 14),
          panel.spacing.x = unit(2.2 + 6 * (label_scale - 1), "lines"))
}

### save the pngs for the deck, sized for a 16:9 slide: one with the caption and
### one without (name-no-caption.png), for slides that put the notes elsewhere
save_slide <- function(plot, name, width = 10, height = 5.6, dir = marshall_png_dir) {
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  save_png <- function(p, file) {
    ggsave(file.path(dir, file), p,
           width = width, height = height, dpi = 300, bg = "transparent", device = ragg::agg_png)
  }
  save_png(plot, paste0(name, ".png"))
  save_png(plot + labs(caption = NULL), paste0(name, "-no-caption.png"))
  invisible(plot)
}

### population ------------------------------------------------------------------

### u.s. population by year: total and adults
read_us_population <- function() {
  read_rds(jr_data_path("analysis", "census", "pep", "census_pep_state.rds")) |>
    filter(group == "Total") |>
    group_by(year) |>
    summarise(pop_total = sum(pop_total), pop_adult = sum(pop_adult), .groups = "drop")
}

### one state's population by year: total and adults
read_state_population <- function(abbr) {
  read_rds(jr_data_path("analysis", "census", "pep", "census_pep_state.rds")) |>
    filter(group == "Total", as.character(state_abbr) == abbr) |>
    select(year, pop_total, pop_adult)
}

### non-hispanic white and black residents (race alone), u.s., from acs 5-year
### table b03002, one row per ending year, as in the data snapshot. cached in
### data/, since the census api is only needed when a new vintage comes out.
### a pull needs CENSUS_API_KEY in .Renviron
acs_cache_path <- file.path(marshall_data_dir, "acs-race-national.csv")

read_acs_race <- function(years = 2009:2024, refresh = FALSE) {
  if (file.exists(acs_cache_path) && !refresh) {
    cached <- read_csv(acs_cache_path, show_col_types = FALSE)
    if (all(years %in% cached$acs_year)) return(filter(cached, acs_year %in% years))
  }
  key <- Sys.getenv("CENSUS_API_KEY")
  if (!nzchar(key)) {
    stop("data/acs-race-national.csv is missing years, and pulling them needs CENSUS_API_KEY in .Renviron ",
         "(free key: https://api.census.gov/data/key_signup.html)", call. = FALSE)
  }
  rows <- map(years, \(y) {
    url <- sprintf("https://api.census.gov/data/%d/acs/acs5?get=B03002_003E,B03002_004E&for=us:1&key=%s", y, key)
    x <- jsonlite::fromJSON(url)
    tibble(acs_year = y, pop_white_nh = as.numeric(x[2, 1]), pop_black_nh = as.numeric(x[2, 2]))
  }) |>
    list_rbind()
  dir.create(marshall_data_dir, showWarnings = FALSE)
  write_csv(rows, acs_cache_path)
  rows
}

### slide 3: crime ---------------------------------------------------------------

violent_offenses <- c("Homicide", "Rape", "Robbery", "Aggravated assault")
property_offenses <- c("Burglary", "Larceny", "Motor vehicle theft")

### u.s. crime rates per 100k, adding up the 50 states and dc from the fbi's
### state estimates; state (an abbreviation) gives that state's rates instead
us_crime_rates <- function(from = first_year, state = NULL) {
  srs <- read_rds(jr_data_path("analysis", "fbi", "srs", "fbi_srs_estimated_crimes_state.rds")) |>
    filter(indicator == "Incidents reported", year >= from,
           is.null(state) | as.character(state_abbr) %in% state)
  pop <- srs |>
    distinct(year, state_abbr, pop_total) |>
    group_by(year) |>
    summarise(pop = sum(pop_total), .groups = "drop")
  srs |>
    mutate(type = if_else(group %in% violent_offenses, "Violent crime", "Property crime")) |>
    group_by(year, type) |>
    summarise(n = sum(n), .groups = "drop") |>
    pivot_wider(names_from = type, values_from = n) |>
    mutate(`All crime` = `Violent crime` + `Property crime`) |>
    left_join(pop, by = "year") |>
    pivot_longer(c(`All crime`, `Violent crime`, `Property crime`), names_to = "series", values_to = "n") |>
    mutate(value = 1e5 * n / pop)
}

### slides 4, 5, 7: cde arrests --------------------------------------------------

### cde arrest offense ids; rape arrests sit under the legacy definition
cde_violent_ids <- c(Homicide = 11, Rape = 20, Robbery = 30, `Aggravated assault` = 50)
cde_drug_id <- 150

### ages the fbi counts as juvenile (under 18)
juvenile_ages <- c("Under 10", "Under 11", "10-12", "11-12", "13-14", "15", "16", "17", "Juvenile Other")

### every arrest number the slides use, one tidy row per year x offense x field
### x category; pulled once from the cde api and cached, since a full pull is
### about 250 calls. geo is "national" or a state path such as "state/WA",
### each with its own cache file
cde_cache_path <- function(geo = "national") {
  file.path(marshall_data_dir, paste0("cde-arrests-", tolower(gsub("/", "-", geo)), ".csv"))
}

### only the offense-years missing from the cache are pulled, then added to it
read_cde_arrests <- function(years, offenses = c("all", cde_violent_ids), refresh = FALSE, geo = "national") {
  cache <- cde_cache_path(geo)
  want <- expand_grid(year = years, offense = as.character(offenses))
  cached <- if (file.exists(cache) && !refresh) {
    read_csv(cache, show_col_types = FALSE, col_types = cols(offense = "c"))
  } else {
    tibble(year = numeric(), offense = character(), field = character(), category = character(), value = numeric())
  }
  missing <- anti_join(want, distinct(cached, year, offense), by = c("year", "offense"))
  if (nrow(missing) > 0) {
    new_rows <- missing |>
      pmap(\(year, offense) cde_arrest_rows(offense, year, geo)) |>
      list_rbind()
    cached <- bind_rows(cached, new_rows)
    dir.create(marshall_data_dir, showWarnings = FALSE)
    write_csv(cached, cache)
  }
  semi_join(cached, want, by = c("year", "offense"))
}

### one offense-year from the api, flattened; "all" also brings the share of
### the population covered by reporting agencies. a state's coverage comes
### first in the api's tooltips, ahead of the u.s.
cde_arrest_rows <- function(offense, year, geo = "national") {
  totals <- cde_arrest_call(offense, year, "totals", geo)
  flatten <- function(field) {
    x <- unlist(totals[[field]])
    if (length(x) == 0) return(NULL)
    tibble(field = field, category = names(x), value = as.numeric(x))
  }
  out <- bind_rows(
    flatten("Arrestee Sex"), flatten("Arrestee Race"), flatten("Offense Name"),
    flatten("Male Arrests By Age"), flatten("Female Arrests By Age")
  )
  if (offense == "all") {
    counts <- cde_arrest_call(offense, year, "counts", geo)
    coverage <- mean(unlist(counts$tooltips[["Percent of Population Coverage"]][[1]])) / 100
    out <- bind_rows(out, tibble(field = "Coverage", category = "Share of population covered", value = coverage))
  }
  mutate(out, year = year, offense = offense, .before = 1)
}

### same key handling, retries and key masking as read_cde_summarized()
cde_arrest_call <- function(offense, year, type, geo = "national", tries = 6) {
  url <- sprintf(
    "https://api.usa.gov/crime/fbi/cde/arrest/%s/%s?type=%s&from=01-%d&to=12-%d&API_KEY=%s",
    geo, offense, type, year, year, cde_api_key()
  )
  for (attempt in seq_len(tries)) {
    resp <- tryCatch(curl::curl_fetch_memory(url), error = function(e) e)
    status <- if (inherits(resp, "error")) NA else resp$status_code
    if (!is.na(status) && status == 200) return(jsonlite::fromJSON(rawToChar(resp$content)))
    if (!is.na(status) && status >= 400 && status < 500 && status != 429) break
    if (attempt < tries) Sys.sleep(2^attempt)
  }
  problem <- if (is.na(status)) conditionMessage(resp) else paste("HTTP status", status)
  stop("Could not read CDE arrests ", offense, " ", type, " for ", year, ": ",
       gsub(cde_api_key(), "<key>", problem, fixed = TRUE), call. = FALSE)
}

### the fbi's official national arrest estimates (cius table 29, table 18 in
### 2016), typed in from each year's release. 2021 is blank: the fbi published no
### national estimate that year
read_fbi_arrest_estimates <- function() {
  read_csv(jr_data_path("raw", "fbi", "cius", "fbi_drug_arrests_2005_2025.csv"), show_col_types = FALSE) |>
    filter(!is.na(total_arrests_est)) |>
    transmute(year, `All arrests` = total_arrests_est, `Drug arrests` = drug_abuse_violation_arrests_est)
}

### black-to-white relative rate index: (black arrests / non-hispanic black
### residents) over (white arrests / non-hispanic white residents), with census
### annual estimates. coverage hits both groups alike, so it uses reported counts
### as they are
arrest_rate_ratio <- function(arrests, race_pop, offense_id = "all") {
  arrests |>
    filter(offense == offense_id, field == "Arrestee Race",
           category %in% c("Black or African American", "White")) |>
    select(year, category, value) |>
    pivot_wider(names_from = category, values_from = value) |>
    inner_join(race_pop, by = "year") |>
    mutate(
      black_rate = 1e5 * `Black or African American` / pop_black_nh,
      white_rate = 1e5 * White / pop_white_nh,
      value = black_rate / white_rate
    )
}

### u.s. residents ages 10-17 by year, from the census single-year-of-age files.
### each vintage covers its own decade, so years don't overlap
read_us_youth_population <- function() {
  files <- c("sc-est2009-alldata6-all.csv", "sc-est2019-alldata6.csv", "sc-est2025-alldata6.csv")
  map(files, \(f) {
    read_csv(jr_data_path("raw", "census", "pep", f), show_col_types = FALSE,
             col_select = c(SEX, ORIGIN, AGE, starts_with("POPESTIMATE"))) |>
      filter(SEX == 0, ORIGIN == 0, AGE %in% 10:17) |>
      summarise(across(starts_with("POPESTIMATE"), sum)) |>
      pivot_longer(everything(), names_to = "year", values_to = "pop_youth",
                   names_transform = \(x) as.numeric(sub("POPESTIMATE", "", x)))
  }) |>
    list_rbind() |>
    distinct(year, .keep_all = TRUE)
}

### u.s. non-hispanic white and black residents (race alone) by year, from the
### same census files; state_fips (e.g., 53, or several) sums those states
### instead, and min_age = 18 counts adults only
read_us_race_population <- function(state_fips = NULL, min_age = 0) {
  files <- c("sc-est2009-alldata6-all.csv", "sc-est2019-alldata6.csv", "sc-est2025-alldata6.csv")
  map(files, \(f) {
    read_csv(jr_data_path("raw", "census", "pep", f), show_col_types = FALSE,
             col_select = c(STATE, SEX, ORIGIN, RACE, AGE, starts_with("POPESTIMATE"))) |>
      filter(SEX == 0, ORIGIN == 1, RACE %in% 1:2, AGE >= min_age,
             is.null(state_fips) | as.numeric(STATE) %in% state_fips) |>
      group_by(RACE) |>
      summarise(across(starts_with("POPESTIMATE"), sum)) |>
      pivot_longer(-RACE, names_to = "year", values_to = "pop",
                   names_transform = \(x) as.numeric(sub("POPESTIMATE", "", x)))
  }) |>
    list_rbind() |>
    distinct(year, RACE, .keep_all = TRUE) |>
    mutate(group = if_else(RACE == 1, "pop_white_nh", "pop_black_nh")) |>
    select(-RACE) |>
    pivot_wider(names_from = group, values_from = pop)
}

youth_series <- "Youth (ages 10–17)"
adult_series <- "Adults (18 and older)"

### violent arrests (homicide, rape, robbery, aggravated assault) for youth and
### adults, scaled by coverage, as rates per 100k residents ages 10-17 and 18+.
### youth arrests include the few under 10, as in the fbi and ojjdp rates.
### years without population have an NA rate but keep their estimated count
youth_adult_violent <- function(arrests, pop, youth_pop) {
  coverage <- arrests |>
    filter(offense == "all", field == "Coverage") |>
    select(year, coverage = value)
  arrests |>
    filter(offense %in% as.character(cde_violent_ids), field %in% c("Male Arrests By Age", "Female Arrests By Age")) |>
    mutate(series = if_else(category %in% juvenile_ages, youth_series, adult_series)) |>
    group_by(year, series) |>
    summarise(reported = sum(value), .groups = "drop") |>
    left_join(coverage, by = "year") |>
    left_join(select(pop, year, pop_adult), by = "year") |>
    left_join(youth_pop, by = "year") |>
    mutate(estimated = reported / coverage,
           population = if_else(series == youth_series, pop_youth, pop_adult),
           value = 1e5 * estimated / population) |>
    select(year, series, reported, estimated, population, value)
}

### slides 6, 8, 22: prisons ------------------------------------------------------

### national prisoner statistics, 1978-2022, one row per state and year; the
### "ST" row is the 50-state total. negative codes mean missing or not
### applicable
read_nps <- function() {
  read_tsv(
    jr_data_path("raw", "bjs", "nps", "ICPSR_38871-V1", "ICPSR_38871", "DS0001", "38871-0001-Data.tsv"),
    show_col_types = FALSE,
    col_select = c(YEAR, STATE, JURTOTM, JURTOTF, COMMITM, COMMITF, PARNOM, PARNOF, PARNEWM, PARNEWF,
                   ADCRNOM, ADCRNOF, ADCRNEWM, ADCRNEWF)
  ) |>
    mutate(across(-c(YEAR, STATE), \(x) if_else(x < 0, NA_real_, x))) |>
    transmute(
      year = YEAR, state_abbr = STATE,
      prison_pop = JURTOTM + JURTOTF,
      new_court = COMMITM + COMMITF,
      ### supervision violations: anyone returned from parole or other conditional
      ### release, with or without a new sentence
      violation_technical = PARNOM + PARNOF + coalesce(ADCRNOM, 0) + coalesce(ADCRNOF, 0),
      violation_new_sentence = PARNEWM + PARNEWF + coalesce(ADCRNEWM, 0) + coalesce(ADCRNEWF, 0),
      violations = violation_technical + violation_new_sentence
    )
}

### prison admissions by race and hispanic origin from bjs's national corrections
### reporting program, one row per state and year from `from` on. keeps only
### states that report admissions with race every year with an unknown share
### under max_unknown, so changes in who reports don't drive the trend. also
### drops states whose hispanic share of admissions is under min_hispanic of
### their hispanic share of adults (2016), since a state that doesn't record
### ethnicity counts hispanic people as white; those are attr "dropped"
read_ncrp_race_admissions <- function(from = 2012, max_unknown = 0.1, min_hispanic = 0.25) {
  groups <- c(Total = "total", `Black, non-Hispanic` = "black", `White, non-Hispanic` = "white",
              `Hispanic or Latino, any race` = "hispanic", Unknown = "unknown")
  adm <- read_rds(jr_data_path("analysis", "bjs", "ncrp", "bjs_ncrp_state.rds")) |>
    filter(indicator == "Prison admissions", year >= from, group %in% names(groups),
           group_cat == "race_eth_det" | group == "Total") |>
    transmute(year, state_abbr = as.character(state_abbr), state_fips = as.numeric(as.character(state_fips)),
              group = groups[group], n) |>
    pivot_wider(names_from = group, values_from = n) |>
    group_by(state_abbr) |>
    filter(n_distinct(year) == max(year) - from + 1,
           all(!is.na(total) & !is.na(black) & !is.na(white) & coalesce(unknown / total, 1) < max_unknown)) |>
    ungroup()
  hispanic_adults <- read_csv(jr_data_path("raw", "census", "pep", "sc-est2019-alldata6.csv"), show_col_types = FALSE,
                              col_select = c(STATE, SEX, ORIGIN, AGE, POPESTIMATE2016)) |>
    filter(SEX == 0, AGE >= 18, ORIGIN %in% 1:2) |>
    group_by(state_fips = as.numeric(STATE)) |>
    summarise(pop_share = sum(POPESTIMATE2016[ORIGIN == 2]) / sum(POPESTIMATE2016))
  hispanic_check <- adm |>
    group_by(state_abbr, state_fips) |>
    summarise(adm_share = sum(hispanic) / sum(total), .groups = "drop") |>
    left_join(hispanic_adults, by = "state_fips") |>
    mutate(ok = coalesce(adm_share / pop_share >= min_hispanic, FALSE))
  kept <- filter(adm, state_abbr %in% hispanic_check$state_abbr[hispanic_check$ok])
  attr(kept, "dropped") <- sort(hispanic_check$state_abbr[!hispanic_check$ok])
  kept
}

### black-to-white prison admission rate ratio for the states in adm, with rates
### per 100k adults; race_pop is read_us_race_population() for the same states
admission_rate_ratio <- function(adm, race_pop) {
  adm |>
    group_by(year) |>
    summarise(black = sum(black), white = sum(white), .groups = "drop") |>
    inner_join(race_pop, by = "year") |>
    mutate(black_rate = 1e5 * black / pop_black_nh, white_rate = 1e5 * white / pop_white_nh,
           value = black_rate / white_rate)
}

### prison admissions for probation and parole violations, by state, 2018-2023,
### from csg's more community, less confinement survey (in z_ARCHIVE). keeps the
### states that report both every year, so changes in who reports don't drive the trend
read_mclc_violations <- function() {
  agg <- read_rds(file.path(
    csgjcr::csg_sp_path(), "z_ARCHIVE", "50 State Revocations Project", "MCLC Shiny App",
    "data", "analysis", "svii_agg.rds"
  ))
  agg |>
    filter(type == "Admissions", violation_type == "Both", supervision_type %in% c("Probation", "Parole")) |>
    transmute(state_abbr = as.character(state_abbr), year,
              series = paste(supervision_type, "violations"), value = n) |>
    group_by(state_abbr) |>
    filter(sum(!is.na(value)) == n_distinct(agg$year) * 2) |>
    ungroup()
}

### 2023 prison counts under state jurisdiction from the prisoners series, which
### runs a year past the nps file
read_prisoners_2023 <- function() {
  read_csv(jr_data_path("analysis", "bjs", "prisoners_series", "prisoners_by_jurisdiction.csv"),
           show_col_types = FALSE) |>
    filter(year == 2023, geo_name %in% c(state.name, "District of Columbia")) |>
    mutate(state_abbr = state.abb[match(geo_name, state.name)]) |>
    select(year, geo_name, state_abbr, prison_pop = total)
}

### state prison population and rate per 100k residents, matching the data
### snapshot (everyone under state jurisdiction, all residents). state (an
### abbreviation) gives one state's, with pop holding that state's population
us_prison_rate <- function(nps, prisoners_2023, pop, from = first_year, state = NULL) {
  latest <- if (is.null(state)) prisoners_2023 else filter(prisoners_2023, state_abbr == state)
  nps |>
    filter(state_abbr == (state %||% "ST"), year >= from) |>
    select(year, prison_pop) |>
    bind_rows(summarise(latest, year = 2023, prison_pop = sum(prison_pop))) |>
    left_join(pop, by = "year") |>
    mutate(value = 1e5 * prison_pop / pop_total)
}

### slide 9: recidivism -------------------------------------------------------------

read_recidivism <- function() {
  read_csv(recidivism_path(), show_col_types = FALSE) |>
    filter(!is.na(recid_rate), !is.na(releases))
}

### release-weighted 3-year reincarceration rate per cohort, for every state
### reporting that cohort and for a fixed set that reports every cohort in
### panel_years, so changes in which states report don't drive the trend
recidivism_trend <- function(recid, panel_years = 2010:2020) {
  panel_states <- recidivism_panel_states(recid, panel_years)
  pooled <- function(df, label) {
    df |>
      group_by(year) |>
      summarise(value = 100 * sum(recid) / sum(releases), states = n(), .groups = "drop") |>
      mutate(series = label)
  }
  bind_rows(
    pooled(recid, "All reporting states"),
    pooled(filter(recid, state_name %in% panel_states, year %in% panel_years),
           paste0("Same ", length(panel_states), " states each year"))
  )
}

### states with a rate for every cohort in panel_years
recidivism_panel_states <- function(recid, panel_years = 2010:2020) {
  recid |>
    filter(year %in% panel_years) |>
    count(state_name) |>
    filter(n == length(panel_years)) |>
    pull(state_name)
}

### each state's rate (percent) in two cohorts, and the change between them
recidivism_state_change <- function(recid, states, from = 2010, to = 2020) {
  recid |>
    filter(state_name %in% states, year %in% c(from, to)) |>
    transmute(state_name, period = if_else(year == from, "from_rate", "to_rate"),
              rate = 100 * recid / releases) |>
    pivot_wider(names_from = period, values_from = rate) |>
    mutate(change = to_rate - from_rate)
}

### the 50 states, 1 goal comparison: each state's 2016 rate (2017 when 2016 is
### missing) against its end_year rate, for states with both, release-weighted
recidivism_baseline_change <- function(recid, end_year = 2021) {
  states <- recid |>
    filter(year %in% c(2016, 2017, end_year)) |>
    group_by(state_name) |>
    filter(any(year == end_year), any(year %in% c(2016, 2017))) |>
    filter(year == end_year | year == min(year)) |>
    mutate(period = if_else(year == end_year, "end", "baseline")) |>
    ungroup()
  by_state <- states |>
    select(state_name, period, recid_rate) |>
    pivot_wider(names_from = period, values_from = recid_rate)
  pooled <- states |>
    group_by(period) |>
    summarise(value = 100 * sum(recid) / sum(releases), states = n(), .groups = "drop")
  list(pooled = pooled, fell = sum(by_state$end < by_state$baseline),
       rose = sum(by_state$end > by_state$baseline))
}

### slide 10: probation ----------------------------------------------------------

### people on probation at year end; bjs probation and parole tables from 2010,
### council on criminal justice's compilation of the same bjs series before that
### geo is a geo_name in the bjs file; the ccj backfill for earlier years is
### national, so a state starts with bjs's first year
us_probation <- function(pop, from = first_year, geo = "United States") {
  bjs <- read_csv(jr_data_path("analysis", "bjs", "ppus", "adults_on_probation_by_jurisdiction.csv"),
                  show_col_types = FALSE) |>
    filter(geo_name == geo) |>
    select(year, probation = `Probation population on December 31st`)
  ccj <- if (geo == "United States") {
    read_csv(jr_data_path("raw", "ccj", "correctional_control", "ccj_probation_1980_2023.csv"),
             show_col_types = FALSE) |>
      select(year, probation = `Number of People on Probation`) |>
      filter(!year %in% bjs$year)
  }
  bind_rows(ccj, bjs) |>
    filter(year >= from) |>
    arrange(year) |>
    left_join(pop, by = "year") |>
    mutate(rate = 1e5 * probation / pop_adult)
}

### slides 13, 14: staffing and cost ------------------------------------------------

### inflation index from R/page-data.R, as a multiplier into to_year dollars
inflation_multiplier <- function(to_year) {
  idx <- suppressWarnings(read_inflation_index())
  transmute(idx, year, multiplier = idx$inflation_index[idx$year == to_year] / inflation_index)
}

### correctional officer pay and workload from bls oews (all employers, so
### local jails are in there too). bls skips a few states some years, so both
### measures only use states with numbers that year: pay is a job-weighted mean,
### and people per officer matches each state's officers to its own prison count
us_correctional_officers <- function(nps, prisoners_2023) {
  prison <- nps |>
    filter(!state_abbr %in% c("ST", "US", "FE")) |>
    select(year, state_abbr, prison_pop) |>
    bind_rows(select(prisoners_2023, year, state_abbr, prison_pop))
  read_rds(jr_data_path("analysis", "bls", "oews", "bls_oews_state.rds")) |>
    filter(group == "Correctional Officers and Jailers",
           indicator %in% c("Total employment", "Mean annual wage")) |>
    ### the library file's 2019 rows have no state abbreviation, so go by name
    mutate(state_abbr = coalesce(as.character(state_abbr), state.abb[match(state_name, state.name)],
                                 if_else(state_name == "District of Columbia", "DC", NA))) |>
    select(year, state_abbr, indicator, n) |>
    pivot_wider(names_from = indicator, values_from = n) |>
    filter(!is.na(`Total employment`), !is.na(`Mean annual wage`)) |>
    left_join(prison, by = c("year", "state_abbr")) |>
    group_by(year) |>
    summarise(
      mean_wage = weighted.mean(`Mean annual wage`, `Total employment`),
      per_officer = sum(prison_pop[!is.na(prison_pop)]) / sum(`Total employment`[!is.na(prison_pop)]),
      states = n(),
      .groups = "drop"
    ) |>
    ### no prison counts by state past 2023
    mutate(per_officer = if_else(year > 2023, NA_real_, per_officer))
}

### average yearly pay for a few oews occupations, a job-weighted mean across
### states (bls only publishes state files here, no national one). each year
### keeps the states with both a job count and a wage
us_oews_pay <- function(groups = c("Correctional Officers and Jailers",
                                   "First-Line Supervisors of Correctional Officers",
                                   "Total")) {
  read_rds(jr_data_path("analysis", "bls", "oews", "bls_oews_state.rds")) |>
    filter(group %in% groups, indicator %in% c("Total employment", "Mean annual wage")) |>
    select(year, state_name, group, indicator, n) |>
    pivot_wider(names_from = indicator, values_from = n) |>
    filter(!is.na(`Total employment`), !is.na(`Mean annual wage`)) |>
    group_by(year, group) |>
    summarise(mean_wage = weighted.mean(`Mean annual wage`, `Total employment`),
              jobs = sum(`Total employment`), states = n(), .groups = "drop")
}

### u.s. state government direct spending on corrections (operations and
### capital, in dollars) by state fiscal year, from the census annual survey of
### state and local government finances. 2017 on comes from the census time
### series; earlier years from each year's static table (table 1, "state
### government amount"). both are in thousands. geo is "United States" or a
### state name
read_census_state_corrections <- function(geo = "United States") {
  series <- read_csv(
    jr_data_path("raw", "census", "asslgf", "GOVTIMESERIES", "GS00LOCALFIN-2017_2024-20260928-Data.csv"),
    show_col_types = FALSE, col_types = cols(.default = "c"), name_repair = "unique_quiet"
  ) |>
    filter(NAME == geo, GOVTYPE == "002",
           AGG_DESC_LABEL == "Expenditure - Direct Expenditure - General Expenditure - Correction - Total Expenditure") |>
    transmute(year = as.numeric(time), corrections = 1e3 * as.numeric(AMOUNT))

  ### the static tables split states across a "1a" and a "1b" file, with the
  ### u.s. total heading as "United States Total"
  static_dir <- jr_data_path("raw", "census", "asslgf", "static_tables")
  heading <- if (geo == "United States") "United States Total" else geo
  static <- map(2010:(min(series$year) - 1), \(y) {
    files <- list.files(static_dir, pattern = sprintf("^%02dslsstab1[ab]", y %% 100), full.names = TRUE)
    found <- NULL
    for (file in files) {
      sheet <- suppressMessages(readxl::read_excel(file, col_names = FALSE, col_types = "text"))
      ### columns move between years (2012 has no CV columns), so find the
      ### geography's block by its heading in the "Description" row, then its
      ### first "State" column under it
      desc_col <- which(apply(sheet, 2, \(x) any(x %in% "Description")))[1]
      head_row <- which(sheet[[desc_col]] == "Description")[1]
      block_col <- which(unlist(sheet[head_row, ]) == heading)[1]
      if (is.na(block_col)) next
      labels <- unlist(sheet[head_row + 1, ])
      state_col <- which(labels == "State" & seq_along(labels) >= block_col)[1]
      row <- which(sheet[[desc_col]] == "Correction")
      if (length(row) != 1 || is.na(state_col)) stop("can't find state corrections in ", basename(file), call. = FALSE)
      found <- tibble(year = y, corrections = 1e3 * as.numeric(sheet[[state_col]][row]))
      break
    }
    if (is.null(found)) stop("no ASSLGF static table for ", geo, " in ", y, call. = FALSE)
    found
  }) |>
    list_rbind()

  bind_rows(static, series) |>
    arrange(year)
}

### slide 16: map -----------------------------------------------------------------

### hex grid shared with the site's maps, in web mercator as on the site; in
### longitude and latitude the hexes stretch from north to south
read_hex_states <- function() {
  sf::read_sf("data/us_states_hexgrid.geojson") |>
    select(state_abbr = iso3166_2) |>
    sf::st_transform(3857)
}

### split states into thirds; low values are leading for every measure here,
### and for the change maps the largest declines are most improved
tercile_status <- function(x, labels = c("Leading", "Middle", "Trailing")) {
  cut(x, quantile(x, c(0, 1 / 3, 2 / 3, 1), na.rm = TRUE), include.lowest = TRUE, labels = labels)
}

status_colors <- c(
  Leading = site_colors[["blue"]], Middle = site_colors[["gray_light"]],
  Trailing = site_colors[["orange"]], `No data` = "white"
)

### the same colors for the change maps, by how much each state improved
improve_colors <- setNames(unname(status_colors), c("Most improved", "Middle", "Least improved", "No data"))

### every hex for every measure, with each state's status, or "No data"; measures
### has state_abbr, measure and status, and fills is a named vector by status
hex_map_data <- function(hex, measures, fills) {
  measure_levels <- if (is.factor(measures$measure)) levels(measures$measure) else unique(measures$measure)
  hex |>
    cross_join(tibble(measure = measure_levels)) |>
    left_join(mutate(measures, measure = as.character(measure), status = as.character(status)),
              by = c("state_abbr", "measure")) |>
    mutate(status = factor(coalesce(status, "No data"), levels = names(fills)),
           measure = factor(measure, levels = measure_levels))
}

### level and change together: below or above the median rate, and whether the
### rate fell by at least improve_cut percent
level_change_colors <- c(
  `Low and improving` = site_colors[["blue"]], `Low and holding` = site_colors[["pale_blue"]],
  `High and improving` = site_colors[["light_orange"]], `High and holding` = site_colors[["orange"]],
  `No data` = "white"
)
level_change_status <- function(level, change, improve_cut = 10) {
  low <- level <= median(level, na.rm = TRUE)
  improving <- change <= -improve_cut
  if_else(is.na(level) | is.na(change), NA_character_,
          paste(if_else(low, "Low", "High"), "and", if_else(improving, "improving", "holding")))
}

### hex maps of state status, one panel per measure in map_data; a single
### measure gets a full-size map with larger labels. statuses named in dark
### have dark fills, so their labels are white
hex_measure_map <- function(map_data, fills, title, subtitle, caption, dark = names(fills)[c(1, 3)]) {
  single <- n_distinct(map_data$measure) == 1
  dark_fills <- dark
  label_points <- map_data |>
    mutate(geometry = sf::st_centroid(geometry)) |>
    mutate(x = sf::st_coordinates(geometry)[, 1], y = sf::st_coordinates(geometry)[, 2],
           dark = status %in% dark_fills)
  ggplot(map_data) +
    geom_sf(aes(fill = status), color = "white", linewidth = if (single) 0.7 else 0.4) +
    geom_sf(data = filter(map_data, status == "No data"), fill = NA, color = site_colors[["border"]],
            linewidth = if (single) 0.7 else 0.4) +
    geom_text(data = label_points, aes(x, y, label = state_abbr, color = dark),
              family = chart_font, fontface = "bold", size = (if (single) 3.4 else 2) * label_scale) +
    (if (!single) facet_wrap(~measure, ncol = 3)) +
    ### outline the legend keys so the white "no data" key shows
    scale_fill_manual(values = fills, drop = FALSE, name = NULL,
                      guide = guide_legend(override.aes = list(color = site_colors[["border"]]))) +
    scale_color_manual(values = c(`TRUE` = "white", `FALSE` = site_colors[["text"]]), guide = "none") +
    coord_sf(datum = NA) +
    labs(title = title, subtitle = subtitle, x = NULL, y = NULL, caption = caption) +
    theme_slide() +
    theme(
      panel.grid.major.y = element_blank(), axis.line.x = element_blank(), axis.ticks.x = element_blank(),
      axis.text = element_blank(), legend.position = "top", legend.justification = "left",
      legend.text = element_text(color = site_colors[["text"]], size = if (single) 12 else 10),
      legend.key.size = unit(if (single) 0.6 else 0.45, "cm"),
      plot.margin = margin(14, 14, 10, 14)
    )
}
