### settings shared by 01-prep-nibrs-relationship.R and nibrs-solve-rate-explore.qmd
### sourced from the project root, after R/page-data.R

nibrs_dir <- "analysis/nibrs_solve_rate"
nibrs_data_dir <- file.path(nibrs_dir, "data")
nibrs_png_dir <- file.path(nibrs_dir, "png")
nibrs_year <- 2025

relationship_path <- file.path(nibrs_data_dir, sprintf("nibrs_relationship_%d.csv", nibrs_year))
coverage_path <- file.path(nibrs_data_dir, sprintf("nibrs_coverage_%d.csv", nibrs_year))
victim_type_path <- file.path(nibrs_data_dir, sprintf("nibrs_victim_types_%d.csv", nibrs_year))

### the eight index crimes, most serious first: violent offenses as on the site
### (nibrs_offense_codes in R/page-data.R), then property offenses. each victim
### counts once, under the most serious index offense against them
property_offenses <- c("Burglary", "Larceny", "Motor vehicle theft", "Arson")
index_offenses <- c(violent_offenses, property_offenses)
nibrs_index_codes <- c(
  nibrs_offense_codes,
  list(
    Burglary = "220",
    Larceny = c("23A", "23B", "23C", "23D", "23E", "23F", "23G", "23H"),
    `Motor vehicle theft` = "240",
    Arson = "200"
  )
)

### one row per NIBRS code with its offense and rank, 1 most serious
index_code_lookup <- tibble(offense = names(nibrs_index_codes), offense_code = unname(nibrs_index_codes)) |>
  unnest(offense_code) |>
  mutate(offense_rank = match(offense, index_offenses))

### victim-offender relationship groups, closest first. a victim with several
### offenders takes the closest. "victim was offender" marks mutual fights and
### counts only when it's the victim's only relationship. victims with no
### relationship row, which NIBRS allows for property crimes, are "Not recorded"
relationship_groups <- list(
  `Intimate partner` = c("SE", "CS", "BG", "HR", "XS", "XR"),
  Family = c("CH", "PA", "SB", "GC", "GP", "IL", "SC", "SP", "SS", "OF", "CF", "FP", "FC"),
  `Other known` = c("AQ", "BE", "EE", "ER", "FR", "NE", "OK", "CO"),
  Stranger = "ST",
  Unknown = "RU",
  `Victim was offender` = "VO"
)
not_recorded <- "Not recorded"
relationship_levels <- c(names(relationship_groups), not_recorded)
known_groups <- c("Intimate partner", "Family", "Other known")

### one row per relationship code with its group and rank, 1 closest
relationship_lookup <- tibble(relationship = names(relationship_groups),
                              relationship_code = unname(relationship_groups)) |>
  unnest(relationship_code) |>
  mutate(relationship_rank = match(relationship, names(relationship_groups)))

### victim types that are people: individuals and law enforcement officers
person_victim_codes <- c("I", "L")

outcome_levels <- c("arrest", "exceptional", "not_cleared")

demographics_path <- file.path(nibrs_data_dir, sprintf("nibrs_victim_demographics_%d.csv", nibrs_year))
offender_race_path <- file.path(nibrs_data_dir, sprintf("nibrs_offender_race_%d.csv", nibrs_year))

### race and ethnicity groups: Hispanic of any race, then by race. people with
### unknown or unspecified ethnicity count under their race
hispanic_label <- "Hispanic"
race_groups <- list(
  White = "W",
  Black = "B",
  `American Indian or Alaska Native` = "I",
  `Asian or Pacific Islander` = c("A", "AP", "C", "J", "P"),
  `Other or multiple` = c("O", "M"),
  Unknown = c("U", "NS")
)
race_eth_levels <- c(hispanic_label, names(race_groups))
race_lookup <- tibble(race_group = names(race_groups), race_code = unname(race_groups)) |>
  unnest(race_code)

### one race and ethnicity group per person from NIBRS race and ethnicity codes;
### a race code missing from race_lookup is an error
race_eth_group <- function(race_code, ethnicity_code) {
  unmapped <- setdiff(na.omit(race_code), race_lookup$race_code)
  if (length(unmapped) > 0) stop("Race codes with no group: ", paste(unmapped, collapse = ", "))
  race <- race_lookup$race_group[match(race_code, race_lookup$race_code)]
  case_when(ethnicity_code %in% "H" ~ hispanic_label,
            is.na(race) ~ "Unknown",
            .default = race)
}

sex_levels <- c("Female", "Male", "Unknown")
sex_group <- function(sex_code) {
  case_when(sex_code %in% "F" ~ "Female", sex_code %in% "M" ~ "Male", .default = "Unknown")
}

### offender race for a victim's incident: the group shared by every offender
### whose race is known, "Mixed" when they differ, "Unknown" when none is known
mixed_label <- "Mixed"
offender_race_levels <- c(race_eth_levels[race_eth_levels != "Unknown"], mixed_label, "Unknown")
incident_offender_race <- function(incident_id, race_eth) {
  tibble(incident_id, race_eth) |>
    filter(race_eth != "Unknown") |>
    summarize(offender_race_eth = if (n_distinct(race_eth) == 1) first(race_eth) else mixed_label,
              .by = incident_id)
}

### relationship groups collapsed for the demographic counts
relationship_simple_levels <- c("Known", "Stranger", "Unknown or not recorded", "Victim was offender")
relationship_simple <- function(relationship) {
  case_when(relationship %in% known_groups ~ "Known",
            relationship %in% c("Unknown", not_recorded) ~ "Unknown or not recorded",
            .default = relationship)
}

### model controls for violent victims, built by 01 and fit by 02 ----------------

model_victims_path <- file.path(nibrs_data_dir, sprintf("nibrs_model_victims_%d.rds", nibrs_year))
model_estimates_path <- file.path(nibrs_data_dir, sprintf("nibrs_model_estimates_%d.csv", nibrs_year))
model_fit_path <- file.path(nibrs_data_dir, sprintf("nibrs_model_fit_%d.csv", nibrs_year))
model_logit_path <- file.path(nibrs_data_dir, sprintf("nibrs_model_logit_check_%d.csv", nibrs_year))

### victim age groups from NIBRS age_num: whole years, or NN, NB and BB for
### newborns; NS and anything else is unknown
age_levels <- c("Under 18", "18-24", "25-34", "35-49", "50-64", "65+", "Unknown")
age_group <- function(age_num) {
  age <- suppressWarnings(as.numeric(age_num))
  age[age_num %in% c("NN", "NB", "BB")] <- 0
  cut(age, c(-Inf, 18, 25, 35, 50, 65, Inf), labels = age_levels[-7], right = FALSE) |>
    as.character() |>
    coalesce("Unknown")
}

### weapon groups, from the weapon codes on one offense; a firearm wins
weapon_levels <- c("Firearm", "Knife", "Personal weapons", "Other weapon", "None or unknown")
weapon_code_group <- function(weapon_code) {
  case_when(str_detect(weapon_code, "^(0[1-9]|1[0-5])A?$") ~ "Firearm",
            weapon_code == "20" ~ "Knife",
            weapon_code == "40" ~ "Personal weapons",
            weapon_code %in% c("95", "99") | is.na(weapon_code) ~ "None or unknown",
            .default = "Other weapon")
}
### the highest weapon group among several codes, in weapon_levels order
top_weapon <- function(groups) weapon_levels[min(match(groups, weapon_levels))]

### location groups by NIBRS location code; an unlisted code is an error
location_levels <- c("Residence", "Street or parking", "Commercial or public", "Other or unknown")
location_groups <- list(
  Residence = "20",
  `Street or parking` = c("13", "18"),
  `Commercial or public` = c("01", "02", "03", "04", "05", "06", "07", "08", "09", "10", "11", "12", "14",
                             "15", "16", "17", "19", "21", "22", "23", "24", "37", "38", "39", "40", "41",
                             "42", "44", "45", "46", "47", "48", "49", "50", "51", "52", "53", "54", "55",
                             "56", "57"),
  `Other or unknown` = c("00", "25", "58")
)
location_group <- function(location_code) {
  lookup <- tibble(group = names(location_groups), code = unname(location_groups)) |> unnest(code)
  unmapped <- setdiff(na.omit(location_code), lookup$code)
  if (length(unmapped) > 0) stop("Location codes with no group: ", paste(unmapped, collapse = ", "))
  coalesce(lookup$group[match(location_code, lookup$code)], "Other or unknown")
}

### injury groups: the most serious of a victim's injury codes
injury_levels <- c("Serious", "Minor", "None", "Not recorded")
injury_code_group <- function(injury_code) {
  case_when(injury_code %in% c("B", "I", "L", "O", "T", "U", "G") ~ "Serious",
            injury_code == "M" ~ "Minor",
            injury_code == "N" ~ "None",
            .default = "Not recorded")
}

### night is 8 p.m. to 5:59 a.m. by the incident hour
time_levels <- c("Day", "Night", "Unknown")
time_group <- function(incident_hour) {
  hour <- suppressWarnings(as.numeric(incident_hour))
  case_when(is.na(hour) ~ "Unknown", hour >= 20 | hour < 6 ~ "Night", .default = "Day")
}
