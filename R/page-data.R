## settings and data prep shared by the national and state pages

### path inside the SharePoint data library, whose folder name is capitalized
### differently on different synced machines
jr_data_path <- function(...) {
  root <- csgjcr::csg_sp_path()
  lib <- grep("^public_data_library$", list.files(root), ignore.case = TRUE, value = TRUE)
  if (length(lib) == 0) {
    stop("No Public_Data_Library folder found in ", root, call. = FALSE)
  }
  file.path(root, lib[1], ...)
}

### year that maps, tables and agency changes compare against, the start of
### the 2020–2025 period the pages report on
base_year <- 2020

### states without reliable clearance data in the base or latest year
states_to_exclude_from_solved_rate_viz <- c("Illinois")

### state page setup shared by the full and backlog-only pages
### abbr is the page's state param, e.g., "DC"; state is the full name
state_name_from_abbr <- function(abbr) csgjcr::csg_state_convert(abbr, from = "abbr", "name")
state_place_text <- function(abbr) {
  if (abbr == "DC") "the District of Columbia" else state_name_from_abbr(abbr)
}
shows_solve_rates <- function(state) !state %in% states_to_exclude_from_solved_rate_viz

### shown in place of solve-rate sections on pages without solve-rate data
no_solve_data_sentence <- function(place) {
  paste(place, "did not report enough data on solved crime to the FBI to make reliable estimates.")
}

### a mid-document YAML block setting show-solved, which shows or hides the
### solve-rate sections; when-meta needs a YAML boolean, and an inline-R value
### in the title block arrives as a string
show_solved_meta <- function(show_solved) {
  cat("---\nshow-solved: ", tolower(show_solved), "\n---\n", sep = "")
}

### the NIBRS transition cut reporting in 2021, so solve rates for that year show
### only where reporting agencies covered at least min_solve_coverage of the population
### coverage comes from R/download-ucr-coverage.R
low_coverage_solve_year <- 2021
min_solve_coverage <- 0.7
solve_coverage_path <- "data/ucr_coverage_2021.csv"

### homicide charts pool SHR from shr_first_year on, leaving out shr_skip_years,
### where the NIBRS transition left coverage low
shr_first_year <- 2020
shr_skip_years <- 2021

### SHR years as charts and text show them, e.g., "2020–2025, excluding 2021"
shr_years_text <- function(last_year, first_year = shr_first_year, skip = shr_skip_years) {
  skip <- skip[skip >= first_year & skip <= last_year]
  paste0(first_year, "–", last_year, if (length(skip) > 0) paste0(", excluding ", paste(skip, collapse = " and ")))
}

### the clearance screen hides solve rates for state-years where agencies that
### reported at least min_screen_reported violent offenses but no clearances hold
### at least max_no_clearance_share of the state's reported violent offenses
### R/01-prep-agency-county-data.R writes the screen and the repaired rates that
### replace failed clearances
max_no_clearance_share <- 0.05
min_screen_reported <- 10
clearance_screen_path <- "data/clearance_screen.rds"
clearance_repairs_path <- "data/clearance_repairs.rds"

### agencies serving at least min_pop_no_violent_crime residents that report no
### violent crime, or reporting at least min_screen_reported violent offenses and
### no clearances, are flagged as incomplete in the agency tables and left off the map
min_pop_no_violent_crime <- 10000

### solve rates from fewer than min_rate_reported incidents show in gray in the
### agency tables and drop from the homicide panels and city charts
min_rate_reported <- 10

### the agency-level page compares city police departments serving at least this
### many residents
min_city_population <- 250000

### the arrest vs exceptional means charts leave out departments whose NIBRS
### violent incidents fall below this share of their summary-count violent
### crimes, a sign of incomplete incident data; in 2025 that drops Phoenix
### (27%) and eight departments at 61-75%, and the typical one is near 85%
min_nibrs_share <- 0.75

### city agencies left out of the agency-level page, by ORI
### St. Petersburg PD's 2025 clearances look incomplete: 4% of violent crime
### solved, down from 35% in 2019, with no robbery or aggravated assault solved
city_agencies_excluded <- c("FL0521400")

### repaired offenses the pages show. The others count toward the violent crime
### total but have no solve rate of their own
repaired_offenses_shown <- c("Robbery", "Aggravated assault")

### label for the all-offense total in solve-rate exclusions and exports
total_label <- "Violent crime"

### the methodology names states where reporting agencies cover less than this
### share of the population
low_coverage_threshold <- 0.9

### share of a trend's range added above and below it on the y-axis
axis_expansion_mult <- 0.5

### C-CPI-U index for inflation-adjusting expenditures
### from: https://www.census.gov/topics/income-poverty/income/guidance/current-vs-constant-dollars.html
inflation_index_path <- "data/annual-index-value_annual-percent-change_2025.xls"

### every chart and map color, from the Crime Without Consequence microsite's
### 50-state crime data page, plus orange for solve rates below the comparison
### rate; muted text keeps 4.5:1 contrast on white
site_colors <- c(
  navy = "#001E35", dark_blue = "#004270", blue = "#005DA6", slate = "#7397B0",
  teal = "#2DEBC3", dark_teal = "#17B894", light_teal = "#8FE8D2", pale_blue = "#D7E3EE",
  white = "#FFFFFF", text = "#000000", dark_gray = "#33404D", muted = "#5A6470",
  baseline = "#9FB0C0", border = "#C9D3DC", grid = "#DDE3E9",
  ### the gray of Bootstrap's tab boxes, so untabbed charts get the same frame
  frame = "#DEDEDF",
  orange = "#9A4A0A", light_orange = "#FBE8DA",
  ### handout charts: black, white and grays, since teal and blue carry meaning elsewhere
  gray_dark = "#4D4D4D", gray_mid = "#9E9E9E", gray_light = "#D9D9D9", gray_pale = "#F0F0F0",
  ### state and county maps, in the palettes of the site's earlier versions
  map_dark_blue = "#00475D", map_blue = "#007392", map_mid_blue = "#4FA6C8",
  map_light_blue = "#9ED4EF", map_pale_blue = "#D4E9F8",
  map_light_orange = "#EDB799", map_orange = "#D25E2D", map_dark_orange = "#7B3014",
  map_null = "#E8E8E8",
  ### white-to-black county map, in even steps of lightness
  map_black = "#1B1B1B", map_gray_dark = "#4D4D4D", map_gray = "#868686", map_gray_light = "#C4C4C4",
  ### blue-to-black county map, around csg_blue in csgjcr
  map_csg_dark = "#002E63", map_csg_blue = "#0055B8", map_csg_mid = "#5F97DB", map_csg_pale = "#CADCF3",
  ### deep end of the teal national rate maps
  map_deep_teal = "#0B6B63"
)

### national map palettes, diverging for changes (navy to teal) and sequential for rates
change_colors <- unname(site_colors[c("navy", "blue", "pale_blue", "white", "light_teal", "teal", "dark_teal")])
rate_colors <- unname(site_colors[c("pale_blue", "slate", "blue", "navy")])

### national rate map colors for index.qmd's map_palette param, lowest rate first
### the change maps are navy to teal in both
rate_map_palettes <- list(
  blue = rate_colors,
  teal = unname(site_colors[c("light_teal", "dark_teal", "map_deep_teal", "navy")])
)

### county map solve-rate classes, in whole percents
### the breaks split 2025 counties with 25 or more incidents into groups of similar size
county_map_breaks <- c(35, 45, 55, 65)
county_map_colors <- unname(site_colors[c("map_pale_blue", "map_light_blue", "map_mid_blue",
                                          "map_blue", "map_dark_blue")])

### counties without a rate are gray, so they stand apart from every class
county_map_null_color <- site_colors[["map_null"]]
county_map_border <- list(color = site_colors[["text"]], width = 0.45)

### diagonal lines on white, for counties without a rate
map_hatch <- function(stroke) {
  list(pattern = list(
    path = list(d = "M 0 6 L 6 0 M -1 1 L 1 -1 M 5 7 L 7 5", stroke = stroke, strokeWidth = 1.2),
    width = 6, height = 6, backgroundColor = site_colors[["white"]]
  ))
}

### county map looks for state-viol-crime.qmd's map_palette param, with colors
### from the lowest solve-rate class to the highest
### gray runs from black to white and csg from black to pale blue, so lighter is
### better; both hatch counties without a rate, since gray or white would blend in
county_map_palettes <- list(
  blue = list(colors = county_map_colors, null_color = county_map_null_color, border = county_map_border),
  gray = list(
    colors = unname(site_colors[c("map_black", "map_gray_dark", "map_gray", "map_gray_light", "white")]),
    null_color = map_hatch(site_colors[["slate"]]),
    border = list(color = site_colors[["gray_mid"]], width = 0.7)
  ),
  csg = list(
    colors = unname(site_colors[c("text", "map_csg_dark", "map_csg_blue", "map_csg_mid", "map_csg_pale")]),
    null_color = map_hatch(site_colors[["gray_mid"]]),
    border = list(color = site_colors[["gray_mid"]], width = 0.7)
  )
)

### backlog charts sum unsolved crime from this year through the latest year
backlog_first_year <- 2020

### offense colors for every chart, in the backlog charts' stack order, bottom to top
offense_colors <- c(
  "Aggravated assault" = site_colors[["blue"]],
  "Robbery"            = site_colors[["slate"]],
  "Rape"               = site_colors[["teal"]],
  "Homicide"           = site_colors[["navy"]]
)
offense_pal <- tibble(color = unname(offense_colors), crime = names(offense_colors))
offense_color <- function(offense) unname(offense_colors[offense])

backlog_colors <- c(reported = site_colors[["navy"]], solved = site_colors[["blue"]],
                    unsolved = site_colors[["pale_blue"]], unsplit = site_colors[["baseline"]])

### violent offenses in the order of the agency data columns and data exports
### page tables order offenses by table_offenses in R/utils.R
violent_offenses <- c("Homicide", "Rape", "Robbery", "Aggravated assault")

### NIBRS offense codes for each violent offense, following the FBI's
### definitions: homicide leaves out negligent manslaughter (09B) and rape
### leaves out fondling (11D)
nibrs_offense_codes <- list(
  Homicide = "09A",
  Rape = c("11A", "11B", "11C"),
  Robbery = "120",
  `Aggravated assault` = "13A"
)

### the most serious violent offense among an incident's NIBRS codes, under the
### hierarchy rule (violent_offenses order), or NA when none is violent
nibrs_top_offense <- function(codes) {
  for (offense in violent_offenses) {
    if (any(codes %in% nibrs_offense_codes[[offense]])) return(offense)
  }
  NA_character_
}

### path to one state's NIBRS incident zip for a year, in Public_Data_Library,
### downloaded from the Crime Data Explorer if it isn't there yet. the downloads
### page links each file through an endpoint that answers with a short-lived
### link; no API key needed
nibrs_zip <- function(state, year) {
  dir <- jr_data_path("raw", "fbi", "nibrs", "incident", year)
  path <- file.path(dir, sprintf("%s-%d.zip", state, year))
  if (file.exists(path)) return(path)

  key <- sprintf("nibrs/incident/%d/%s-%d.zip", year, state, year)
  link <- jsonlite::fromJSON(paste0("https://cde.ucr.cjis.gov/LATEST/s3/signedurl?key=", key))[[key]]
  if (is.null(link)) stop("The Crime Data Explorer has no file for ", key)
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  ### a temporary name, so an interrupted download is not kept
  partial <- paste0(path, ".part")
  download.file(link, partial, mode = "wb", quiet = TRUE)
  file.rename(partial, path)
  path
}

### the given columns of one table in a state's NIBRS zip, as text; table and
### column names differ in case between states, so both match without case
read_nibrs_table <- function(zip, table, columns) {
  files <- unzip(zip, list = TRUE)$Name
  file <- files[tolower(basename(files)) == tolower(paste0(table, ".csv"))]
  if (length(file) != 1) stop(basename(zip), " has no ", table, ".csv")
  exdir <- file.path(tempdir(), basename(zip))
  path <- unzip(zip, files = file, exdir = exdir)
  on.exit(unlink(path))
  readr::read_csv(path, col_types = readr::cols(.default = "c"), col_select = dplyr::all_of(columns),
                  name_repair = tolower, progress = FALSE)
}

### one row per state, year and offense with reported, unsolved and cleared counts
### raw is fbi_srs_estimated_crimes_state.rds from Public_Data_Library
### pop_total in raw is Census PEP state population, not an FBI figure
prep_srs_state <- function(raw) {
  raw |>
    mutate(crime_cat = if_else(group %in% violent_offenses, "Violent", "Property")) |>
    select(-state_fips, -group_cat, -starts_with("rate")) |>
    filter(indicator != "Unsolved rate") |>
    pivot_wider(names_from = indicator, values_from = n) |>
    janitor::clean_names() |>
    select(
      year, state_name, state_abbr, group, crime_cat, pop_total,
      incidents_reported, incidents_unsolved, incidents_cleared
    ) |>
    mutate(incidents_reported_rate_total = incidents_reported / pop_total)
}

read_srs_state <- function(screen = read_rds(clearance_screen_path),
                           repairs = read_rds(clearance_repairs_path)) {
  read_rds(jr_data_path("analysis", "fbi", "srs", "fbi_srs_estimated_crimes_state.rds")) |>
    prep_srs_state() |>
    repair_clearances(repairs) |>
    flag_screened_solve_rates(screen, repairs)
}

### replace cleared and unsolved counts where repairs give a state clearance rate
repair_clearances <- function(srs, repairs) {
  key <- paste(srs$year, srs$state_name, srs$group)
  rate <- repairs$pct_cleared[match(key, paste(repairs$year, repairs$state_name, repairs$group))]
  mutate(
    srs,
    incidents_cleared = if_else(is.na(rate), incidents_cleared, incidents_reported * rate),
    incidents_unsolved = if_else(is.na(rate), incidents_unsolved, incidents_reported - incidents_cleared)
  )
}

### hide_total_solve marks state-years whose violent crime solve rate the pages hide
### hide_offense_solve marks offense rows whose own solve rate the pages hide
### screened state-years without repairs hide both. Repaired offenses outside
### repaired_offenses_shown hide only their own rate
flag_screened_solve_rates <- function(srs, screen, repairs,
                                      max_share = max_no_clearance_share,
                                      shown = repaired_offenses_shown,
                                      exclude = states_to_exclude_from_solved_rate_viz) {
  repaired_years <- distinct(repairs, year, state_name)
  incomplete <- count(repairs, year, state_name) |> filter(n != length(violent_offenses))
  if (nrow(incomplete) > 0) stop("Clearance repairs need every violent offense for a state-year")

  ### a year without screen rows would pass unscreened
  shown_years <- intersect(unique(srs$year), (max(srs$year) - 10):max(srs$year))
  unscreened <- setdiff(shown_years, screen$year)
  if (length(unscreened) > 0) {
    stop(
      "The clearance screen has no rows for ", paste(sort(unscreened), collapse = ", "),
      ". Rerun R/01-prep-agency-county-data.R with a later agency_year"
    )
  }

  failed <- screen |>
    filter(share_no_clearances >= max_share) |>
    anti_join(repaired_years, by = c("year", "state_name"))
  failed_key <- paste(failed$year, failed$state_name)
  hidden_repairs <- filter(repairs, !group %in% shown)
  hidden_key <- paste(hidden_repairs$year, hidden_repairs$state_name, hidden_repairs$group)

  flagged <- mutate(
    srs,
    hide_total_solve = paste(year, state_name) %in% failed_key,
    hide_offense_solve = hide_total_solve | paste(year, state_name, group) %in% hidden_key
  )

  ### maps and narrative compare these years, so a hidden rate in one needs a decision
  compared <- c(base_year, max(srs$year) - 10, max(srs$year))
  conflicts <- flagged |>
    filter(crime_cat == "Violent", year %in% compared, hide_offense_solve, !state_name %in% exclude) |>
    distinct(year, state_name)
  if (nrow(conflicts) > 0) {
    stop(
      "The clearance screen hides solve rates in a compared year: ",
      paste(conflicts$state_name, conflicts$year, collapse = ", ")
    )
  }
  flagged
}

### TRUE for rows whose solve rates the clearance screen hides
### rows without a group, or with total_label, are violent crime totals
screened_out <- function(df) {
  column <- function(name) if (name %in% names(df)) df[[name]] else rep(NA, nrow(df))
  total <- if ("group" %in% names(df)) df$group %in% total_label else rep(TRUE, nrow(df))
  coalesce(if_else(total, column("hide_total_solve"), column("hide_offense_solve")), FALSE)
}

add_solve_rates <- function(df) {
  mutate(
    df,
    incidents_solved = incidents_reported - incidents_unsolved,
    pct_solved = incidents_solved / incidents_reported
  )
}

### violent crime rows from first_year on for one state, or every state
### labeled as the United States when state is NULL
violent_rows <- function(srs, first_year, state = NULL) {
  srs <- filter(srs, crime_cat == "Violent", year >= first_year)
  if (is.null(state)) {
    mutate(srs, state_name = "United States", state_abbr = "U.S.")
  } else {
    filter(srs, state_name == state)
  }
}

### all violent crime by year for one state, or the US when state is NULL
### homicide rows carry the population once per state
### a state keeps its hide_total_solve flag, and the US never has one
violent_totals <- function(srs, first_year, state = NULL) {
  flag <- if (is.null(state)) character() else "hide_total_solve"
  violent_rows(srs, first_year, state) |>
    group_by(year, state_name, state_abbr) |>
    summarize(
      pop_total = sum(pop_total[group == "Homicide"], na.rm = TRUE),
      across(c(incidents_reported, incidents_unsolved), \(x) sum(x, na.rm = TRUE)),
      across(any_of(flag), any),
      .groups = "drop"
    ) |>
    mutate(incidents_reported_rate_total = incidents_reported / pop_total) |>
    add_solve_rates()
}

### violent crime by year and offense for one state, or the US when state is NULL
violent_by_offense <- function(srs, first_year, state = NULL) {
  rows <- violent_rows(srs, first_year, state)
  if (!is.null(state)) return(add_solve_rates(rows))

  rows |>
    group_by(year, state_name, state_abbr, group) |>
    summarize(
      across(c(pop_total, incidents_reported, incidents_unsolved), \(x) sum(x, na.rm = TRUE)),
      .groups = "drop"
    ) |>
    mutate(incidents_reported_rate_total = incidents_reported / pop_total) |>
    add_solve_rates()
}

### states pooled into US solve rates, leaving out the excluded states and rows
### the clearance screen hides. US crime counts and rates pool every state
solve_rate_pool <- function(srs, exclude = states_to_exclude_from_solved_rate_viz, by_offense = FALSE) {
  hidden <- if (by_offense) "hide_offense_solve" else "hide_total_solve"
  keep <- !srs$state_name %in% exclude
  if (hidden %in% names(srs)) keep <- keep & !coalesce(srs[[hidden]], FALSE)
  srs[keep, ]
}

### US violent crime by year, or by year and offense when by_offense is TRUE
### the solve rate pools every state except the excluded ones, and solved and
### unsolved counts apply that rate to the reported count for every state
us_solve_trend <- function(srs, first_year, by_offense = FALSE,
                           exclude = states_to_exclude_from_solved_rate_viz) {
  summarize_us <- if (by_offense) violent_by_offense else violent_totals
  pooled_rates <- solve_rate_pool(srs, exclude, by_offense) |>
    summarize_us(first_year) |>
    select(any_of(c("year", "group")), pct_solved)

  us <- summarize_us(srs, first_year) |>
    select(-incidents_unsolved, -incidents_solved, -pct_solved) |>
    left_join(pooled_rates, by = setdiff(names(pooled_rates), "pct_solved")) |>
    mutate(
      incidents_solved = incidents_reported * pct_solved,
      incidents_unsolved = incidents_reported - incidents_solved
    )

  ### a missing pooled rate would print "NA%" in tooltips
  if (anyNA(us$pct_solved)) stop("US solve trend has years or offenses without a pooled solve rate")
  us
}

### pooled US solve rate by offense in one year, named by snake_case offense
us_solve_benchmark <- function(srs, year, exclude = states_to_exclude_from_solved_rate_viz) {
  solve_rate_pool(srs, exclude, by_offense = TRUE) |>
    violent_by_offense(year) |>
    filter(year == !!year) |>
    pull(pct_solved, name = group) |>
    set_names(janitor::make_clean_names)
}

### crime rate per 100k residents by offense in one year, named by snake_case offense
### rows is violent_by_offense() output for one state or the US
offense_rate_benchmark <- function(rows, year) {
  rows <- filter(rows, year == !!year)
  if (nrow(rows) == 0) stop("No ", year, " crime rates by offense", call. = FALSE)
  rows |>
    mutate(rate_100k = incidents_reported_rate_total * 1e5) |>
    pull(rate_100k, name = group) |>
    set_names(janitor::make_clean_names)
}

### population, violent crime incidents, rate per 100k and solve rate in year
### `to`, with changes since `from`
### rates is violent_totals() output; solves defaults to rates, and the US page
### passes us_solve_trend() output; hidden solve rates are NA
### rate_change is in percent and solve_change in percentage points
total_rate_benchmark <- function(rates, from, to, solves = rates) {
  one_row <- function(df, y) {
    row <- df[df$year == y, ]
    if (nrow(row) != 1) stop("Expected one ", y, " row, found ", nrow(row), call. = FALSE)
    row
  }
  solve_rate <- function(y) {
    row <- one_row(solves, y)
    if (isTRUE(row[["hide_total_solve"]])) NA_real_ else row$pct_solved
  }
  latest <- one_row(rates, to)
  list(
    population = latest$pop_total,
    incidents = latest$incidents_reported,
    rate_100k = latest$incidents_reported_rate_total * 1e5,
    rate_change = pct_change_between(rates$incidents_reported_rate_total, rates$year, from, to) * 100,
    solve_rate = solve_rate(to),
    solve_change = (solve_rate(to) - solve_rate(from)) * 100
  )
}

### one state's solve rate by offense in one year, named by snake_case offense
### rates come from the state estimates the charts use; screened offenses are NA
state_solve_benchmark <- function(srs, state, year) {
  rows <- filter(srs, crime_cat == "Violent", state_name == state, year == !!year)
  if (nrow(rows) == 0) stop("No ", year, " solve rates for ", state, call. = FALSE)
  rows |>
    add_solve_rates() |>
    mutate(pct_solved = if_else(screened_out(rows), NA_real_, pct_solved)) |>
    pull(pct_solved, name = group) |>
    set_names(janitor::make_clean_names)
}

### population coverage by state, DC and the United States in low_coverage_solve_year
read_solve_coverage <- function(path = solve_coverage_path) {
  read_csv(path, show_col_types = FALSE) |>
    select(state_name, coverage)
}

### TRUE for rows in low_coverage_solve_year, with that year's coverage
solve_coverage_rows <- function(df, coverage_tbl, coverage_year = low_coverage_solve_year) {
  in_year <- df$year == coverage_year
  row_coverage <- coverage_tbl$coverage[match(as.character(df$state_name), coverage_tbl$state_name)]
  if (anyNA(row_coverage[in_year])) stop("Missing ", coverage_year, " coverage for some solve-rate rows")
  list(in_year = in_year, coverage = row_coverage)
}

### TRUE for rows whose solve rates the site hides in low_coverage_solve_year
low_solve_coverage <- function(df, coverage_tbl, min_coverage = min_solve_coverage) {
  rows <- solve_coverage_rows(df, coverage_tbl)
  rows$in_year & rows$coverage < min_coverage
}

### TRUE for rows whose solve rates the site hides for low 2021 coverage, the
### clearance screen or an excluded state
solve_rate_hidden <- function(df, coverage_tbl, exclude = states_to_exclude_from_solved_rate_viz) {
  low_solve_coverage(df, coverage_tbl) | screened_out(df) | df$state_name %in% exclude
}

### solve-rate trend rows, dropping rows solve_rate_hidden marks
### excluded states skip these charts, so this keeps their rows
### coverage_note is a tooltip line for the rows that stay in low_coverage_solve_year
solve_rate_years <- function(df, coverage_tbl) {
  rows <- solve_coverage_rows(df, coverage_tbl)
  df |>
    mutate(coverage_note = if_else(
      rows$in_year,
      sprintf("<br>Agencies covering %.0f%% of the population reported in %d", rows$coverage * 100, low_coverage_solve_year),
      ""
    )) |>
    filter(!solve_rate_hidden(df, coverage_tbl, exclude = character()))
}

### rows from `from` on with backlog, the unsolved crime summed since then, by
### group when df has one. df is violent_totals(), violent_by_offense() or
### us_solve_trend() output
### years whose solve rate solve_rate_hidden() marks have no solved or unsolved
### count and add nothing to the backlog, so a place missing a year shows a minimum
### offenses hidden in a year whose total solve rate shows, such as New York's
### 2022 homicide and rape, also move into an unsplit row (see unsplit_backlog_rows())
add_backlog <- function(df, coverage_tbl, from = backlog_first_year) {
  df <- filter(df, year >= from)
  hidden <- solve_rate_hidden(df, coverage_tbl)
  if ("group" %in% names(df)) {
    ### total_label rows read the state-year's total solve flags
    total_hidden <- solve_rate_hidden(mutate(df, group = total_label), coverage_tbl)
    unsplit <- unsplit_backlog_rows(df[hidden & !total_hidden, ], unique(df$year))
    df <- bind_rows(mutate(df, unsplit = FALSE), unsplit)
    hidden <- c(hidden, rep(FALSE, NROW(unsplit)))
  }
  df |>
    mutate(
      incidents_solved = if_else(hidden, NA_real_, incidents_solved),
      incidents_unsolved = if_else(hidden, NA_real_, incidents_unsolved)
    ) |>
    arrange(year) |>
    mutate(backlog = cumsum(coalesce(incidents_unsolved, 0)), .by = any_of("group"))
}

### one row per year holding the solved and unsolved counts of offenses whose own
### solve rates are hidden, grouped as, e.g., "Homicide and rape, not broken out",
### or NULL when there are none; reported counts stay in the offense rows
unsplit_backlog_rows <- function(rows, years) {
  if (nrow(rows) == 0) return(NULL)
  label <- paste0(str_to_sentence(knitr::combine_words(tolower(sort(unique(rows$group))))),
                  ", not broken out")
  counts <- summarize(rows, across(c(incidents_solved, incidents_unsolved), sum), .by = year)
  tibble(year = years) |>
    left_join(counts, by = "year") |>
    mutate(group = label, unsplit = TRUE)
}

### a state's backlog totals by year, summed from add_backlog() offense rows so
### the total always equals its offenses; a year's solved and unsolved counts
### show only when every offense has a count or an unsplit row covers it
backlog_totals <- function(offenses) {
  unsplit <- if ("unsplit" %in% names(offenses)) offenses$unsplit else FALSE
  offenses |>
    mutate(unsplit = unsplit) |>
    summarize(
      incidents_reported = sum(incidents_reported, na.rm = TRUE),
      across(c(incidents_solved, incidents_unsolved), \(x) {
        if (any(is.na(x[!unsplit])) && !any(!is.na(x[unsplit]))) NA_real_ else sum(x, na.rm = TRUE)
      }),
      backlog = sum(backlog),
      .by = year
    )
}

### first 4 characters of year drop footnote markers (e.g., "20252" is 2025)
read_inflation_index <- function(path = inflation_index_path) {
  readxl::read_xls(path, skip = 2) |>
    select(year = 1, inflation_index = 2) |>
    mutate(year = as.numeric(str_sub(year, 1, 4))) |>
    filter(!is.na(year), !is.na(inflation_index))
}

### convert n to dollars of the latest year in df
adjust_for_inflation <- function(df, inflation_index) {
  df |>
    left_join(inflation_index, by = "year") |>
    mutate(n_inflation_adjusted_latest_year_dollars = n * inflation_index[year == max(year)] / inflation_index)
}

### state and local police protection expenditures for the last 11 survey years
read_police_spending <- function(geo, inflation_index) {
  read_rds(jr_data_path("analysis", "census", "asslgf", "census_asslgf_state.rds")) |>
    filter(
      indicator == "Expenditures",
      group == "Police Protection",
      geo_abbr == geo,
      year >= max(year) - 10
    ) |>
    adjust_for_inflation(inflation_index)
}

### sworn officer counts and rates for the last 11 years
read_lee_officers <- function(geo) {
  read_rds(jr_data_path("analysis", "fbi", "lee", "fbi_lee_state.rds")) |>
    filter(geo_abbr %in% geo, group == "Officers", year >= max(year) - 10)
}

### officer rates use the population covered by reporting agencies
### officers per violent crime divides that rate by violent_rate, crimes per resident
add_officer_rates <- function(lee) {
  mutate(
    lee,
    officer_pop_rate_per_10k = rate_covered * 10000,
    officer_per_violent_offense_1k = rate_covered / violent_rate * 1000
  )
}

### one row per city police department serving min_population or more residents,
### from the agency tables built by R/01-prep-agency-county-data.R
### excluded states, excluded agencies and flagged agencies are left out
### agency_label adds the state, since some agency names repeat across states
city_solve_rows <- function(agencies, agency_offenses, min_population = min_city_population,
                            exclude = states_to_exclude_from_solved_rate_viz,
                            exclude_ori = city_agencies_excluded) {
  offense_counts <- agency_offenses |>
    select(ori, matches("^(n_reported|n_solved|n_reported_rate|solved_rate)_[a-z_]+$"))

  rows <- agencies |>
    mutate(across(c(state_name, state_abbr), as.character)) |>
    filter(
      agency_type == "City",
      population >= min_population,
      !state_name %in% exclude,
      !ori %in% exclude_ori,
      is.na(data_flag)
    ) |>
    select(ori, agency_name, state_name, state_abbr, population, n_reported, n_reported_rate,
           n_solved, solved_rate, n_reported_base, solved_rate_change) |>
    left_join(offense_counts, by = "ori") |>
    mutate(agency_label = paste0(agency_name, " (", state_abbr, ")"), .after = agency_name) |>
    arrange(desc(population))

  if (anyDuplicated(rows$agency_label)) {
    stop("Two city agencies share the label ", rows$agency_label[anyDuplicated(rows$agency_label)], call. = FALSE)
  }
  rows
}

### each state's solve rate and crime rate per 100k in year, by offense and for
### total_label, plus the total solve-rate change in points since from, from the
### same state estimates as the state pages; hidden solve rates are NA
### srs is read_srs_state() output; states holds abbreviations
state_city_benchmarks <- function(srs, states, year, from = base_year) {
  keys <- str_replace_all(str_to_lower(violent_offenses), " ", "_")
  purrr::map(unique(states), \(abbr) {
    state <- state_name_from_abbr(abbr)
    totals <- total_rate_benchmark(violent_totals(srs, from, state), from, year)
    solve <- state_solve_benchmark(srs, state, year)
    crime <- offense_rate_benchmark(violent_by_offense(srs, from, state), year)
    tibble(
      state_abbr = abbr,
      offense = c(total_label, violent_offenses),
      state_solve_rate = c(totals$solve_rate, unname(solve[keys])),
      state_crime_rate = c(totals$rate_100k, unname(crime[keys])),
      state_solve_change = c(totals$solve_change, rep(NA_real_, length(keys)))
    )
  }) |>
    purrr::list_rbind()
}

### one row per city agency and offense, plus a total_label row for all violent
### crime; shown marks rates from at least min_reported incidents
### benchmarks, when given, is state_city_benchmarks() output joined by state
city_solve_long <- function(rows, min_reported = min_rate_reported, benchmarks = NULL) {
  offense_names <- rlang::set_names(violent_offenses, str_replace_all(str_to_lower(violent_offenses), " ", "_"))
  id_cols <- c("ori", "agency_name", "agency_label", "state_abbr", "population")

  by_offense <- rows |>
    select(all_of(id_cols), matches(paste0("_(", paste(names(offense_names), collapse = "|"), ")$"))) |>
    pivot_longer(
      -all_of(id_cols),
      names_to = c(".value", "offense"),
      names_pattern = "^(n_reported_rate|n_reported|n_solved|solved_rate)_(.+)$"
    ) |>
    mutate(offense = unname(offense_names[offense]))

  long <- rows |>
    select(all_of(id_cols), n_reported, n_solved, n_reported_rate, solved_rate) |>
    mutate(offense = total_label) |>
    bind_rows(by_offense)
  if (!is.null(benchmarks)) {
    long <- left_join(long, select(benchmarks, -state_solve_change), by = c("state_abbr", "offense"))
  }

  long |>
    mutate(
      offense = factor(offense, levels = c(total_label, violent_offenses)),
      shown = !is.na(solved_rate) & n_reported >= min_reported
    ) |>
    arrange(offense, desc(solved_rate))
}

### Handout charts -------------------------------------------------------------

### handout map classes for a share of violent crime solved; NA has no data
### the solved map bins the rounded percent it prints, and the unsolved map
### splits at half, so a state just over half solved is "half or fewer unsolved"
solved_share_classes <- c("40% or less", "41–49%", "50–59%", "60% or more", "No reliable data")
unsolved_share_classes <- c("More than half unsolved", "Half or fewer unsolved", "No reliable data")

solved_share_class <- function(pct) {
  shown <- round(100 * pct)
  case_when(
    is.na(shown) ~ "No reliable data",
    shown <= 40 ~ "40% or less",
    shown < 50 ~ "41–49%",
    shown < 60 ~ "50–59%",
    .default = "60% or more"
  )
}

unsolved_share_class <- function(pct) {
  case_when(
    is.na(pct) ~ "No reliable data",
    pct < 0.5 ~ "More than half unsolved",
    .default = "Half or fewer unsolved"
  )
}
