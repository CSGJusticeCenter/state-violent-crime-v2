# Victims of the eight index crimes in 2025 NIBRS data, by their relationship
# to the offender and whether the incident was solved. Run from the project root.
#
# Writes, to analysis/nibrs_solve_rate/data/:
# - nibrs_relationship_2025.csv: victim counts by state, agency, offense,
#   relationship group and outcome, for agencies reporting all 12 months
# - nibrs_coverage_2025.csv: per state, the agencies and population in those
#   full-year agencies, and the state's population
# - nibrs_victim_types_2025.csv: victims by state, offense and whether they are
#   people, since only people have relationships and the counts leave out the rest
#
# Unit: a victim who is a person (an individual or a law enforcement officer),
# under the most serious index offense against them. Relationship: the closest
# among the victim's offenders (relationship_groups in helpers.R). Outcome comes
# from the incident: any arrest, else an exceptional clearance, else not cleared.
# Downloads any state zip not yet in Public_Data_Library (nibrs_zip()).

library(tidyverse)
source("R/page-data.R")
source("analysis/nibrs_solve_rate/helpers.R")

states <- c(state.abb, "DC")

# victims of index crimes in one state's full-year agencies, with offense,
# relationship and outcome, plus counts of all index victims by type
state_victims <- function(state) {
  message(state, ": reading")
  zip <- nibrs_zip(state, nibrs_year)
  read <- \(table, columns) read_nibrs_table(zip, table, columns)

  agencies <- read("agencies", c("agency_id", "ori", "pub_agency_name", "agency_type_name", "population"))
  months <- read("NIBRS_month", c("agency_id", "month_num", "data_year")) |>
    filter(data_year == nibrs_year) |>
    summarize(months = n_distinct(month_num), .by = agency_id)
  agencies <- left_join(agencies, months, by = "agency_id") |>
    mutate(months = coalesce(months, 0L), full_year = months == 12, state_abbr = state)

  incidents <- read("NIBRS_incident", c("incident_id", "agency_id", "incident_date", "cleared_except_id"))
  incident_year <- substr(incidents$incident_date, 1, 4)
  if (any(incident_year != nibrs_year)) {
    message(state, ": dropping ", sum(incident_year != nibrs_year), " incidents outside ", nibrs_year)
  }
  incidents <- filter(incidents, incident_year == nibrs_year)

  offenses <- read("NIBRS_OFFENSE", c("offense_id", "incident_id", "offense_code")) |>
    inner_join(index_code_lookup, by = "offense_code")
  victim_offense <- read("NIBRS_VICTIM_OFFENSE", c("victim_id", "offense_id")) |>
    inner_join(offenses, by = "offense_id") |>
    summarize(offense_rank = min(offense_rank), .by = c(victim_id, incident_id)) |>
    mutate(offense = index_offenses[offense_rank], .keep = "unused")

  victim_types <- read("NIBRS_VICTIM_TYPE", c("victim_type_id", "victim_type_code"))
  victims <- read("NIBRS_VICTIM", c("victim_id", "victim_type_id")) |>
    left_join(victim_types, by = "victim_type_id") |>
    inner_join(victim_offense, by = "victim_id") |>
    inner_join(select(incidents, incident_id, agency_id, cleared_except_id), by = "incident_id") |>
    mutate(person = victim_type_code %in% person_victim_codes)
  if (anyNA(victims$victim_type_code)) stop(state, ": some victims have no victim type")

  type_counts <- victims |>
    inner_join(filter(agencies, full_year) |> select(agency_id), by = "agency_id") |>
    count(offense, person, name = "n_victims") |>
    mutate(state_abbr = state, .before = 1)

  relationship_codes <- read("NIBRS_RELATIONSHIP", c("relationship_id", "relationship_code"))
  unmapped <- setdiff(relationship_codes$relationship_code, relationship_lookup$relationship_code)
  if (length(unmapped) > 0) stop(state, ": relationship codes with no group: ", paste(unmapped, collapse = ", "))
  relationships <- read("NIBRS_VICTIM_OFFENDER_REL", c("victim_id", "relationship_id")) |>
    filter(victim_id %in% victims$victim_id) |>
    left_join(relationship_codes, by = "relationship_id") |>
    left_join(relationship_lookup, by = "relationship_code") |>
    summarize(relationship_rank = min(relationship_rank), .by = victim_id) |>
    mutate(relationship = names(relationship_groups)[relationship_rank], .keep = "unused")

  arrests <- read("NIBRS_ARRESTEE", "incident_id")
  reasons <- read("NIBRS_CLEARED_EXCEPT", c("cleared_except_id", "cleared_except_code"))

  person_victims <- victims |>
    filter(person) |>
    inner_join(filter(agencies, full_year) |> select(agency_id, ori), by = "agency_id") |>
    left_join(relationships, by = "victim_id") |>
    left_join(reasons, by = "cleared_except_id") |>
    mutate(
      relationship = coalesce(relationship, not_recorded),
      outcome = case_when(
        incident_id %in% arrests$incident_id ~ "arrest",
        cleared_except_code != "N" ~ "exceptional",
        .default = "not_cleared"
      )
    )
  if (anyNA(person_victims$cleared_except_code)) stop(state, ": some incidents have no exceptional clearance code")
  if (anyDuplicated(person_victims$victim_id)) stop(state, ": a victim counts more than once")

  counts <- person_victims |>
    count(ori, offense, relationship, outcome, name = "n_victims") |>
    mutate(state_abbr = state, .before = 1)
  if (sum(counts$n_victims) != nrow(person_victims)) stop(state, ": counts don't sum to victims")

  list(counts = counts, agencies = agencies, types = type_counts)
}

# a state whose file is missing or unreadable is reported, not fatal
failed <- character()
results <- map(states, \(state) tryCatch(state_victims(state), error = \(e) {
  message(state, ": skipped, ", conditionMessage(e))
  failed <<- c(failed, state)
  NULL
})) |>
  compact()

agencies <- map(results, "agencies") |> list_rbind()

counts <- map(results, "counts") |>
  list_rbind() |>
  left_join(agencies |> filter(full_year) |>
              transmute(ori, agency_name = pub_agency_name, agency_type = agency_type_name,
                        population = as.numeric(population)),
            by = "ori") |>
  relocate(agency_name, agency_type, population, .after = ori) |>
  mutate(year = nibrs_year, .before = 1) |>
  arrange(state_abbr, desc(population), ori, factor(offense, index_offenses),
          factor(relationship, relationship_levels), factor(outcome, outcome_levels))

if (anyNA(counts$offense) || anyNA(counts$relationship)) stop("Some victims have no offense or relationship group")
if (!all(counts$relationship %in% relationship_levels)) stop("Unexpected relationship group")

state_pop <- read_srs_state() |>
  filter(year == nibrs_year) |>
  distinct(state_name, pop_total) |>
  mutate(state_abbr = csgjcr::csg_state_convert(state_name, from = "name", "abbr"))

nibrs_states <- unique(agencies$state_abbr)
coverage <- agencies |>
  summarize(agencies = n(), full_year_agencies = sum(full_year),
            full_year_population = sum(as.numeric(population)[full_year], na.rm = TRUE),
            .by = state_abbr) |>
  right_join(select(state_pop, state_abbr, state_name, state_population = pop_total), by = "state_abbr") |>
  mutate(across(c(agencies, full_year_agencies, full_year_population), \(x) coalesce(x, 0)),
         coverage = full_year_population / state_population,
         nibrs_file = state_abbr %in% nibrs_states) |>
  relocate(state_name, .after = state_abbr) |>
  arrange(state_abbr)

types <- map(results, "types") |> list_rbind()

dir.create(nibrs_data_dir, recursive = TRUE, showWarnings = FALSE)
write_csv(counts, relationship_path)
write_csv(coverage, coverage_path)
write_csv(types, victim_type_path)

if (length(failed) > 0) message("States skipped: ", paste(failed, collapse = ", "))
message("Wrote ", format(sum(counts$n_victims), big.mark = ","), " victims in ",
        n_distinct(counts$ori), " agencies and ", n_distinct(counts$state_abbr), " states to ", relationship_path)
