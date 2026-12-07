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
