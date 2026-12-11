library(testthat)
library(tidyverse)

source("../R/page-data.R")
source("../analysis/nibrs_solve_rate/helpers.R")

test_that("race_eth_group counts Hispanic people of any race, then by race", {
  expect_equal(
    race_eth_group(c("W", "B", "W", "AP", "P", "M", "U", "NS", NA, "I"),
                   c("N", "N", "H", "U", "X", "N", "H", "N", "N", NA)),
    c("White", "Black", "Hispanic", "Asian or Pacific Islander", "Asian or Pacific Islander",
      "Other or multiple", "Hispanic", "Unknown", "Unknown", "American Indian or Alaska Native")
  )
  expect_error(race_eth_group("Z", "N"), "no group")
})

test_that("sex_group maps F and M and treats everything else as unknown", {
  expect_equal(sex_group(c("F", "M", "U", "X", NA)), c("Female", "Male", "Unknown", "Unknown", "Unknown"))
})

test_that("incident_offender_race keeps a shared group, marks mixes and skips unknowns", {
  out <- incident_offender_race(c("1", "1", "2", "2", "3", "4"),
                                c("Black", "Unknown", "White", "Hispanic", "Unknown", "White"))
  expect_equal(out, tibble(incident_id = c("1", "2", "4"),
                           offender_race_eth = c("Black", "Mixed", "White")))
})

test_that("relationship_simple pools known groups and unknowns", {
  expect_equal(relationship_simple(c("Family", "Stranger", "Not recorded", "Unknown", "Victim was offender")),
               c("Known", "Stranger", "Unknown or not recorded", "Unknown or not recorded", "Victim was offender"))
})

test_that("age_group bins whole years and treats newborn codes as under 18", {
  expect_equal(age_group(c("17", "18", "24", "25", "49", "50", "64", "65", "NB", "BB", "NS", NA)),
               c("Under 18", "18-24", "18-24", "25-34", "35-49", "50-64", "50-64", "65+",
                 "Under 18", "Under 18", "Unknown", "Unknown"))
})

test_that("weapon groups put firearms first", {
  expect_equal(weapon_code_group(c("01", "12A", "15", "16", "20", "40", "95", "99", NA, "30")),
               c("Firearm", "Firearm", "Firearm", "Other weapon", "Knife", "Personal weapons",
                 "None or unknown", "None or unknown", "None or unknown", "Other weapon"))
  expect_equal(top_weapon(c("Knife", "Firearm")), "Firearm")
  expect_equal(top_weapon(c("None or unknown", "Personal weapons")), "Personal weapons")
})

test_that("location_group maps codes and stops on unknown codes", {
  expect_equal(location_group(c("20", "13", "18", "07", "25", NA)),
               c("Residence", "Street or parking", "Street or parking", "Commercial or public",
                 "Other or unknown", "Other or unknown"))
  expect_error(location_group("99"), "no group")
})

test_that("injury and time groups", {
  expect_equal(injury_code_group(c("G", "M", "N", NA)), c("Serious", "Minor", "None", "Not recorded"))
  expect_equal(time_group(c("0", "5", "6", "19", "20", "23", NA, "")),
               c("Night", "Night", "Day", "Day", "Night", "Night", "Unknown", "Unknown"))
})
