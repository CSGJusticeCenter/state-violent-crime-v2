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
# - nibrs_victim_demographics_2025.csv: the same victims by agency, offense,
#   collapsed relationship, victim sex, victim race and ethnicity and outcome,
#   with how many of them have their ethnicity reported (Hispanic or not)
# - nibrs_offender_race_2025.csv: the same victims by state, offense, victim race
#   and ethnicity, the race and ethnicity of the incident's offenders and outcome
# - nibrs_model_victims_2025.rds (git-ignored): one row per violent crime victim
#   with the traits 02-fit-solve-models.R controls for: age, weapon, location,
#   injury, more than one victim and time of day
#
# Unit: a victim who is a person (an individual or a law enforcement officer),
# under the most serious index offense against them. Relationship: the closest
# among the victim's offenders (relationship_groups in helpers.R). Outcome comes
# from the incident: any arrest, else an exceptional clearance, else not cleared.
# Race and ethnicity: Hispanic of any race, else by race (race_eth_group() in helpers.R).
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

  incidents <- read("NIBRS_incident", c("incident_id", "agency_id", "incident_date", "incident_hour", "cleared_except_id"))
  incident_year <- substr(incidents$incident_date, 1, 4)
  if (any(incident_year != nibrs_year)) {
    message(state, ": dropping ", sum(incident_year != nibrs_year), " incidents outside ", nibrs_year)
  }
  incidents <- filter(incidents, incident_year == nibrs_year)

  offenses <- read("NIBRS_OFFENSE", c("offense_id", "incident_id", "offense_code", "location_id")) |>
    inner_join(index_code_lookup, by = "offense_code")
  ### every offense row of each victim's most serious offense, for weapon and location
  top_offenses <- read("NIBRS_VICTIM_OFFENSE", c("victim_id", "offense_id")) |>
    inner_join(offenses, by = "offense_id") |>
    filter(offense_rank == min(offense_rank), .by = victim_id)
  victim_offense <- top_offenses |>
    distinct(victim_id, incident_id, offense_rank) |>
    mutate(offense = index_offenses[offense_rank], .keep = "unused")

  victim_types <- read("NIBRS_VICTIM_TYPE", c("victim_type_id", "victim_type_code"))
  races <- read("REF_RACE", c("race_id", "race_code"))
  ethnicities <- read("NIBRS_ETHNICITY", c("ethnicity_id", "ethnicity_code"))
  with_race_eth <- \(df) df |>
    left_join(races, by = "race_id") |>
    left_join(ethnicities, by = "ethnicity_id") |>
    mutate(race_eth = race_eth_group(race_code, ethnicity_code))
  victims <- read("NIBRS_VICTIM", c("victim_id", "victim_type_id", "sex_code", "race_id", "ethnicity_id", "age_num")) |>
    left_join(victim_types, by = "victim_type_id") |>
    inner_join(victim_offense, by = "victim_id") |>
    inner_join(select(incidents, incident_id, agency_id, incident_hour, cleared_except_id), by = "incident_id") |>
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

  offender_race <- read("NIBRS_OFFENDER", c("incident_id", "race_id", "ethnicity_id")) |>
    filter(incident_id %in% victims$incident_id) |>
    with_race_eth() |>
    with(incident_offender_race(incident_id, race_eth))

  arrests <- read("NIBRS_ARRESTEE", "incident_id")
  reasons <- read("NIBRS_CLEARED_EXCEPT", c("cleared_except_id", "cleared_except_code"))

  person_victims <- victims |>
    filter(person) |>
    inner_join(filter(agencies, full_year) |> select(agency_id, ori), by = "agency_id") |>
    left_join(relationships, by = "victim_id") |>
    left_join(reasons, by = "cleared_except_id") |>
    with_race_eth() |>
    left_join(offender_race, by = "incident_id") |>
    mutate(
      relationship = coalesce(relationship, not_recorded),
      relationship_simple = relationship_simple(relationship),
      victim_sex = sex_group(sex_code),
      victim_race_eth = race_eth,
      offender_race_eth = coalesce(offender_race_eth, "Unknown"),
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

  demographics <- person_victims |>
    summarize(n_victims = n(), n_ethnicity_known = sum(ethnicity_code %in% c("H", "N")),
              .by = c(ori, offense, relationship_simple, victim_sex, victim_race_eth, outcome)) |>
    mutate(state_abbr = state, .before = 1)
  offender <- person_victims |>
    count(offense, victim_race_eth, offender_race_eth, outcome, name = "n_victims") |>
    mutate(state_abbr = state, .before = 1)
  if (sum(demographics$n_victims) != nrow(person_victims) || sum(offender$n_victims) != nrow(person_victims)) {
    stop(state, ": demographic counts don't sum to victims")
  }

  ### victim-level rows for the solve-rate models, violent crimes only
  violent <- filter(person_victims, offense %in% violent_offenses)
  violent_offense_ids <- filter(top_offenses, victim_id %in% violent$victim_id)
  weapon_types <- read("NIBRS_WEAPON_TYPE", c("weapon_id", "weapon_code"))
  weapons <- read("NIBRS_WEAPON", c("offense_id", "weapon_id")) |>
    filter(offense_id %in% violent_offense_ids$offense_id) |>
    left_join(weapon_types, by = "weapon_id") |>
    mutate(weapon = weapon_code_group(weapon_code)) |>
    inner_join(select(violent_offense_ids, victim_id, offense_id), by = "offense_id", relationship = "many-to-many") |>
    summarize(weapon = top_weapon(weapon), .by = victim_id)
  location_types <- read("NIBRS_LOCATION_TYPE", c("location_id", "location_code"))
  locations <- violent_offense_ids |>
    left_join(location_types, by = "location_id") |>
    summarize(location = location_group(first(location_code)), .by = victim_id)
  injury_types <- read("NIBRS_INJURY", c("injury_id", "injury_code"))
  injuries <- read("NIBRS_VICTIM_INJURY", c("victim_id", "injury_id")) |>
    filter(victim_id %in% violent$victim_id) |>
    left_join(injury_types, by = "injury_id") |>
    mutate(injury = injury_code_group(injury_code)) |>
    summarize(injury = injury_levels[min(match(injury, injury_levels))], .by = victim_id)
  people_per_incident <- count(filter(victims, person), incident_id, name = "people")

  model_victims <- violent |>
    left_join(weapons, by = "victim_id") |>
    left_join(locations, by = "victim_id") |>
    left_join(injuries, by = "victim_id") |>
    left_join(people_per_incident, by = "incident_id") |>
    transmute(state_abbr = state, ori, offense, outcome, victim_race_eth, victim_sex,
              age_group = age_group(age_num),
              weapon = coalesce(weapon, "None or unknown"),
              location = coalesce(location, "Other or unknown"),
              injury = coalesce(injury, "Not recorded"),
              multi_victim = people > 1,
              time = time_group(incident_hour),
              relationship_simple)
  if (nrow(model_victims) != nrow(violent)) stop(state, ": model rows don't match violent victims")

  list(counts = counts, agencies = agencies, types = type_counts,
       demographics = demographics, offender = offender, model = model_victims)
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

demographics <- map(results, "demographics") |>
  list_rbind() |>
  mutate(year = nibrs_year, .before = 1) |>
  arrange(state_abbr, ori, factor(offense, index_offenses),
          factor(relationship_simple, relationship_simple_levels), factor(victim_sex, sex_levels),
          factor(victim_race_eth, race_eth_levels), factor(outcome, outcome_levels))
offender <- map(results, "offender") |>
  list_rbind() |>
  mutate(year = nibrs_year, .before = 1) |>
  arrange(state_abbr, factor(offense, index_offenses), factor(victim_race_eth, race_eth_levels),
          factor(offender_race_eth, offender_race_levels), factor(outcome, outcome_levels))
if (sum(demographics$n_victims) != sum(counts$n_victims) || sum(offender$n_victims) != sum(counts$n_victims)) {
  stop("Demographic counts don't match the relationship counts")
}
if (!all(offender$offender_race_eth %in% offender_race_levels)) stop("Unexpected offender race group")

dir.create(nibrs_data_dir, recursive = TRUE, showWarnings = FALSE)
write_csv(counts, relationship_path)
write_csv(coverage, coverage_path)
write_csv(types, victim_type_path)
write_csv(demographics, demographics_path)
write_csv(offender, offender_race_path)

### factors keep the file small; git-ignored, since only 02 reads it
model_victims <- map(results, "model") |>
  list_rbind() |>
  mutate(offense = factor(offense, violent_offenses),
         outcome = factor(outcome, outcome_levels),
         victim_race_eth = factor(victim_race_eth, race_eth_levels),
         victim_sex = factor(victim_sex, sex_levels),
         age_group = factor(age_group, age_levels),
         weapon = factor(weapon, weapon_levels),
         location = factor(location, location_levels),
         injury = factor(injury, injury_levels),
         time = factor(time, time_levels),
         relationship_simple = factor(relationship_simple, relationship_simple_levels),
         across(c(state_abbr, ori), as.factor))
if (nrow(model_victims) != sum(counts$n_victims[counts$offense %in% violent_offenses])) {
  stop("Model rows don't match the violent victims in the relationship counts")
}
write_rds(model_victims, model_victims_path, compress = "xz")

if (length(failed) > 0) message("States skipped: ", paste(failed, collapse = ", "))
message("Wrote ", format(sum(counts$n_victims), big.mark = ","), " victims in ",
        n_distinct(counts$ori), " agencies and ", n_distinct(counts$state_abbr), " states to ", relationship_path)
