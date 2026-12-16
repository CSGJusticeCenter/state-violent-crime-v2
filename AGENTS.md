# AGENTS.md

Quarto site of violent crime and solve-rate pages for each state, DC and the US. See `README.md` for the build steps and layout.

## Running code

- Start R from the project root. `.Rprofile` activates renv there; starting elsewhere loads the wrong library and breaks root-relative paths.
- Don't pass `--vanilla` or `--no-init-file` unless you mean to bypass renv.
- Run tests with `Rscript -e 'testthat::test_dir("tests")'`. Tests source `../R/*.R` and need no SharePoint data.
- Full render takes a while. To check a change, render one state and the US page:

```r
quarto::quarto_render("state-viol-crime.qmd", execute_params = list(state = "NY"),
                      output_file = "state-viol-crime-ny.html", quiet = TRUE)
quarto::quarto_render("index.qmd", output_file = "index.html", quiet = TRUE)
quarto::quarto_render("index-agency-level-analysis.qmd",
                      output_file = "index-agency-level-analysis.html", quiet = TRUE)
```

- Don't run a bare project-wide `quarto render`. `R/02-render-site.R` is the supported path.

## Data

- Source data lives in SharePoint `Public_Data_Library` (formerly `jr_data_library`, without its `data/` level), read with `jr_data_path(...)` from `R/page-data.R`, which finds the library folder in any capitalization under `CSG_SP_PATH`. If a path fails, ask before guessing a new one.
- `data/csg-regions.csv` and the inflation `.xls` are vendored. Their old SharePoint sources moved to `z_ARCHIVE`.

## Site output and deploy

- `_site/` is git-ignored build output. Pushing to GitHub does not deploy, because Netlify builds are stopped.
- `R/02-render-site.R` empties `_site/` before rendering. A one-state test render on a fresh checkout leaves `_site/` with only that page.
- `R/02-render-site.R` renders pages in parallel, each in a temporary copy of the project, because Quarto stages widget libraries in a shared root `libs/` folder. `make_slot()` copies everything except dot files, `_site/`, `_archive/`, `renv/`, `libs/` and `*_files/`. A page that reads from one of those folders works in a one-page render from the root but fails in 02.
- Render processes run with renv's sandbox and lockfile check off. The sandbox lock stalls parallel renders for minutes. These settings go only to the render processes, not the calling R session.
- `R/03-deploy-site.R` checks that every page exists, then uploads `_site/` with the Netlify CLI. On `main` it updates the live site, then deletes branch and PR previews whose branch is gone from GitHub. On other branches it posts a preview at `<branch>--csg-state-violent-crime.netlify.app`.
- Never run the deploy script on `main` without a target, because that replaces the live site. `Rscript R/03-deploy-site.R update-2026` publishes the separate 2026 update site (`csg-state-violent-crime-update-2026.netlify.app`) from any branch and deletes nothing. It leaves out the backlog-only pages and puts a password on the agency-level and NIBRS pages. The password is in the git-ignored `.deploy-password`, as `user:password`. `Rscript R/03-deploy-site.R exploration` publishes the draft agency-level and NIBRS pages, with the rest of the site, to `csg-state-violent-crime-exploration.netlify.app`. Netlify's site-wide password covers that whole site and asks for a password only, with no username; the script stops if it's off. Ask before running it either way, because every Netlify URL is reachable outside the team.
- Pages and chart exports load the logo from `img/csgjc-logo.png` on the live site.

## County map rules

- Single-county agencies use their CDE county.
- Multi-county agencies use the county with the largest share of the agency's place or county subdivision population (PEP 2025), falling back to the largest listed county. `county_fips_all` keeps every county.
- NYC boroughs merge into one map feature (`36NYC`) at load time in `R/local-map-data.R`. No other city is merged.
- Every map runs black to white (`map_shades`), with white as the good outcome: low or falling crime, high or rising solve rates. Striped places (`map_stripes()`) have no reliable rate. The national change maps use classes with a break at zero, and classes use the whole numbers the tooltips show. The national solve rate map uses `county_map_breaks`, so a shade means the same rate on the county maps. National map legends list the best class first.
- Give each striped map on a page its own `map_stripes()` id. A pattern inside a hidden tab doesn't draw.
- Highcharts maps lack AK 02063 and VA 51678, so those agencies appear in tables but not on the map.
- Solve-rate change compares each agency with itself against `base_year` (2020). It shows a dash unless the agency has full reporting in both years.

## Backlog chart rules

- Build the backlog charts with `backlog_charts()` on `add_backlog()` output. Both state page types include `_backlog-charts.qmd`; `index.qmd` calls `backlog_charts()` directly.
- The backlog sums unsolved crime from `backlog_first_year`. Years whose total solve rate the site hides add nothing, and the chart caption names them and says the backlog is a minimum.
- Offenses hidden in a year whose total solve rate shows (New York's 2022 homicide and rape) join one gray "not broken out" slice, so the backlog matches the shown total. The caption says so.
- State totals come from `backlog_totals()`, the sum of the offense rows, so the total line always equals the stacked offenses. `backlog_charts()` stops the render if they differ by more than 0.5%. The U.S. total uses the pooled solve rate and differs from its offenses by about 0.1%.
- Pages without solve-rate data show `no_solve_data_text` in place of the charts.

## City comparison rules

- The agency-level page (`index-agency-level-analysis.qmd`, rendered as `AGENCY` in 02) uses `city_solve_rows()` from `R/page-data.R`. It covers agencies the FBI types as "City" that serve at least `min_city_population` residents, leaving out excluded states (so Chicago), agencies listed by ORI in `city_agencies_excluded` (St. Petersburg PD, for incomplete 2025 clearances) and flagged agencies.
- Labels keep the FBI agency name, not a city name, because jurisdictions don't match city limits. Charts add the state in parentheses because names repeat across states.
- Charts drop an offense rate from fewer than `min_rate_reported` incidents and say how many they drop. Tables show it in gray.
- City rates are compared with U.S. and state rates from the state estimates (`state_city_benchmarks()`). The thin-bar charts mark state rates with diamonds.
- The crime-rate scatter sizes each agency's circle by population served, by area.
- The clearance charts (arrest vs exceptional means) read `data/nibrs_clearance_2025.csv` from `R/download-nibrs-clearance.R`. It counts NIBRS violent incidents by outcome: any arrest, else an exceptional clearance, else not cleared. Rows are agency × offense plus a `total_label` row. Each incident counts once, under its most serious offense (`nibrs_top_offense()`, codes in `nibrs_offense_codes` in `R/page-data.R`), so the offense rows sum to the total and the script stops if they don't. The charts sit in tabs that match "Solve rates by agency". The data file covers agencies of any type nationwide serving `min_city_population` or more; the page keeps only the city departments in `city_rows`. The script downloads each state's NIBRS zip once (about 1 GB in all) and reports a state it can't read instead of stopping. Each tab keeps agencies with at least `min_rate_reported` incidents of that offense. Departments that report only summary data have no NIBRS file rows (`nibrs_missing`). The page also drops departments whose NIBRS violent incidents fall below `min_nibrs_share` of their summary-count violent crimes, a sign of partial incident data (`nibrs_partial`). The section intro names both groups.
- Regional panels use `data/csg-regions.csv` and share axes, with other regions' agencies in gray.

## Handout charts page

- `handout-charts.qmd` (`HANDOUT` in 02) has interactive versions of the Crime Without Consequence handout's charts, pages 1–5, national only, with no text beyond chart titles and the table note.
- The page saves each visual as a self-contained widget, `chart-1.html` to `chart-8.html` in page order, in `exports/html_widgets/`. `R/02-render-site.R` copies them back from the page's render copy. Commit them after they change.
- Page 1 reuses `backlog_charts()` with handout titles. Pages 2–5 read the handout's CSVs through `analysis/crime_wo_conseq/helpers.R`, so they match the printed handout. Page 5 pools the same national series by 5-year period, as page 3 does, with the same footnote.
- Map classes come from `solved_share_class()` and `unsolved_share_class()`. The solved map bins the rounded percent it prints. The unsolved map splits at exactly half.

## NIBRS relationship page

- `analysis/nibrs_solve_rate/nibrs-solve-rate-explore.qmd` (`NIBRS` in 02) renders to `_site/analysis/nibrs_solve_rate/`. It reads the CSVs that `analysis/nibrs_solve_rate/01-prep-nibrs-relationship.R` writes to `analysis/nibrs_solve_rate/data/`.
- The victim demographics sections read `nibrs_victim_demographics_2025.csv` (agency level) and `nibrs_offender_race_2025.csv` (state level), from the same script. Race and ethnicity groups come from `race_eth_group()` in `analysis/nibrs_solve_rate/helpers.R`: Hispanic people of any race, then everyone else by race. Offender race is only described, never given as a solve rate, because it is mostly missing in unsolved cases.
- The "Modeled gaps" section reads the CSVs that `analysis/nibrs_solve_rate/02-fit-solve-models.R` writes (fixest linear probability models with agency fixed effects). 02 reads the git-ignored victim-level `nibrs_model_victims_2025.rds` from 01, so run 01 before 02 on a fresh checkout, or copy the saved file from SharePoint `Crime_Crisis_Unsolved_Crime/nibrs_solve_rate/`. The page doesn't load fixest.

## Table rules

- Build tables with `reactable_template()`. Its default cell shows missing values as `na_text`, a dash that screen readers hear as "not available", and sorts them last. Use cell functions, not `colFormat()` or `na`, which can't render that HTML.
- Solve rate pills are CSG blue and black (`pill_look`). The agency-level page passes `agency_pill_look`, the blue and orange of its charts.
- Each table's note lists every reason a cell shows a dash. Update the note when a new reason appears.
- Footer rows hold state or U.S. totals from the state estimates, not sums of agency rows. Page text and footers read the same `total_rate_benchmark()` values, so they always match.
- State pages stop rendering when the agency year differs from the latest estimate year, since the footers and text would then disagree.
- Offense column order comes from `table_offenses` in `R/utils.R`. Select table data with `offense_column_names()`.

## Conventions

- State pages have no visible page title. A raw `<h1 class="visually-hidden">` names the page for screen readers. A Markdown heading with that class would hide the sections under it.
- Never delete project files. Move retired code and outputs to `_archive/` with `git mv`. Quarto ignores `_`-prefixed folders.
- Shared chart and table helpers go in `R/utils.R`, with tests in `tests/`.
- Chart titles and subtitles go through `hc_chart_title()` and `hc_chart_subtitle()`. Titles are in title case, and so is a subtitle on a chart with an empty title.
- A heading that is a full sentence, ending in a period, is in sentence case. Other page titles and section headings are in title case, by the rules of `title_case()`: write static ones that way by hand, and pass computed page titles through `title_case()`. Tab labels stay in sentence case.
- On the national and state pages, a paragraph that describes a chart goes above it, under the section heading, so it can't read as belonging to the next chart.
- Charts draw no vertical grid lines (`hc_theme_jc`). Horizontal y-axis grid lines stay; without them the y-axis tick marks look like cut-off lines.
- Shared data reads, prep and page settings (base year, excluded states, palettes) go in `R/page-data.R`. Every color is named once in `site_colors` there. Comparison series (the U.S. lines and other states' homicide bars) are black. Source `R/page-data.R` before `R/utils.R`, whose chart themes use those colors.
- Match the existing tidyverse style: native pipe `|>`, snake_case.
- Keep comments short and about present behavior. Don't leave commented-out code; git history has it.
- After adding or upgrading packages, run `renv::snapshot()` and commit `renv.lock`.
- Work on a branch. Don't push or merge without asking.
