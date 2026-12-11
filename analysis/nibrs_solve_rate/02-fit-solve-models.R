# Solve-rate models for violent crime victims in 2025 NIBRS data, by victim race
# and ethnicity, adding controls step by step. Run from the project root after
# 01-prep-nibrs-relationship.R.
#
# Linear probability models: each coefficient is a difference in the chance a
# victim's case was solved, in proportion points, against the reference group.
# One model per offense and outcome (solved, or arrest only), with standard
# errors clustered by agency. Steps:
#   1 race and ethnicity only
#   2 + agency fixed effects
#   3 + victim sex and age
#   4 + weapon, location, injury (not homicide), more than one victim, time of day
#   5 + relationship to the offender, which is partly recorded because a case was solved
#
# Writes, to analysis/nibrs_solve_rate/data/:
# - nibrs_model_estimates_2025.csv: every coefficient of every model
# - nibrs_model_fit_2025.csv: victims, agencies and R-squared of each model
# - nibrs_model_logit_check_2025.csv: race terms of step 4 as a logit, beside the
#   linear model's; the script stops if any race term flips sign while both are
#   significant

library(tidyverse)
library(fixest)
source("R/page-data.R")
source("analysis/nibrs_solve_rate/helpers.R")

excluded_abbr <- csgjcr::csg_state_convert(states_to_exclude_from_solved_rate_viz, from = "name", "abbr")

### reference groups: White, male, 25-34, firearm, residence, no injury, daytime
victims <- read_rds(model_victims_path) |>
  filter(!state_abbr %in% excluded_abbr) |>
  mutate(solved = as.numeric(outcome != "not_cleared"),
         arrest = as.numeric(outcome == "arrest"),
         victim_race_eth = fct_relevel(victim_race_eth, "White"),
         victim_sex = fct_relevel(victim_sex, "Male"),
         age_group = fct_relevel(age_group, "25-34"),
         weapon = fct_relevel(weapon, "Firearm"),
         location = fct_relevel(location, "Residence"),
         injury = fct_relevel(injury, "None"),
         time = fct_relevel(time, "Day"),
         relationship_simple = fct_relevel(relationship_simple, "Stranger"))

### right-hand sides for each step; homicide has no injury field
model_terms <- function(offense) {
  incident <- c("weapon", if (offense != "Homicide") "injury", "location", "multi_victim", "time")
  list(
    `1` = "victim_race_eth",
    `2` = "victim_race_eth",
    `3` = c("victim_race_eth", "victim_sex", "age_group"),
    `4` = c("victim_race_eth", "victim_sex", "age_group", incident),
    `5` = c("victim_race_eth", "victim_sex", "age_group", incident, "relationship_simple")
  )
}
model_formula <- function(outcome, terms, agency) {
  as.formula(paste(outcome, "~", paste(terms, collapse = " + "), if (agency) "| ori"))
}

fit_one <- function(df, offense, outcome, step, terms) {
  message(offense, ", ", outcome, ", step ", step)
  agency <- step != "1"
  model <- feols(model_formula(outcome, terms, agency), data = df, cluster = ~ori)
  list(
    estimates = broom::tidy(model, conf.int = TRUE) |>
      mutate(offense = offense, outcome = outcome, step = as.integer(step), .before = 1),
    fit = tibble(offense = offense, outcome = outcome, step = as.integer(step), victims = nobs(model),
                 agencies = if (agency) length(unique(df$ori[obs(model)])) else n_distinct(df$ori),
                 r2 = unname(r2(model, "r2")), within_r2 = if (agency) unname(r2(model, "wr2")) else NA_real_)
  )
}

fits <- list()
logit_checks <- list()
for (offense in violent_offenses) {
  df <- filter(victims, offense == !!offense) |> droplevels()
  steps <- model_terms(offense)
  for (outcome in c("solved", "arrest")) {
    for (step in names(steps)) {
      fits[[length(fits) + 1]] <- fit_one(df, offense, outcome, step, steps[[step]])
    }
  }
  logit <- feglm(model_formula("solved", steps[["4"]], TRUE), data = df, family = binomial, cluster = ~ori)
  logit_checks[[offense]] <- broom::tidy(logit) |>
    filter(str_starts(term, "victim_race_eth")) |>
    transmute(offense, term, logit_estimate = estimate, logit_p = p.value)
}

estimates <- map(fits, "estimates") |> list_rbind()
fit <- map(fits, "fit") |> list_rbind()

logit_check <- list_rbind(logit_checks) |>
  left_join(estimates |>
              filter(outcome == "solved", step == 4) |>
              select(offense, term, lpm_estimate = estimate, lpm_p = p.value),
            by = c("offense", "term")) |>
  mutate(agree = sign(logit_estimate) == sign(lpm_estimate) | logit_p >= 0.05 | lpm_p >= 0.05)
if (!all(logit_check$agree)) {
  print(filter(logit_check, !agree))
  stop("The logit and linear models disagree on a race term")
}

write_csv(estimates, model_estimates_path)
write_csv(fit, model_fit_path)
write_csv(logit_check, model_logit_path)

message("Wrote ", nrow(estimates), " coefficients from ", nrow(fit), " models to ", model_estimates_path)
