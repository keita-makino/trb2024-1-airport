library(tidyverse)
library(haven)
library(apollo)

apollo_initialise()

model_name <- "iclv_7"

apollo_control <- list(
  modelName = model_name,
  modelDescr = "iclv",
  indivID = "ResponseId",
  outputDirectory = "output/iclv",
  nCores = 4
)

database <- readRDS("data/database.rds")

apollo_beta <- c(
  asc_pt = 0,
  asc_rh = 0,
  asc_dp = 0,
  b_age_35_54_pt = 0,
  b_age_35_54_rh = 0,
  b_age_35_54_dp = 0,
  b_age_55plus_pt = 0,
  b_age_55plus_rh = 0,
  b_age_55plus_dp = 0,
  b_income_50_99_pt = 0,
  b_income_50_99_rh = 0,
  b_income_50_99_dp = 0,
  b_income_100_149_pt = 0,
  b_income_100_149_rh = 0,
  b_income_100_149_dp = 0,
  b_income_150plus_pt = 0,
  b_income_150plus_rh = 0,
  b_income_150plus_dp = 0,
  b_gender_nonwoman_pt = 0,
  b_gender_nonwoman_rh = 0,
  b_gender_nonwoman_dp = 0,
  b_education_bachelor_pt = 0,
  b_education_bachelor_rh = 0,
  b_education_bachelor_dp = 0,
  b_education_graduate_pt = 0,
  b_education_graduate_rh = 0,
  b_education_graduate_dp = 0,
  b_race_whitealone_pt = 0,
  b_race_whitealone_rh = 0,
  b_race_whitealone_dp = 0,
  b_household_vehicle_1_pt = 0,
  b_household_vehicle_1_rh = 0,
  b_household_vehicle_1_dp = 0,
  b_household_vehicle_2plus_pt = 0,
  b_household_vehicle_2plus_rh = 0,
  b_household_vehicle_2plus_dp = 0,
  b_num_flights_lastyear_pt = 0,
  b_num_flights_lastyear_rh = 0,
  b_num_flights_lastyear_dp = 0,
  b_availability_pv = 0,
  b_availability_pt = 0,
  b_availability_rh = 0,
  b_easeofuse_pv = 0,
  b_easeofuse_pt = 0,
  b_easeofuse_rh = 0,
  b_accessibility_pv = 0,
  b_accessibility_pt = 0,
  b_accessibility_rh = 0,
  b_accessibility_home_pt = 0,
  b_affordability_pv = 0,
  b_affordability_pt = 0,
  b_cleanliness_pv = 0,
  b_cleanliness_pt = 0,
  b_cleanliness_rh = 0,
  b_cleanliness_vehicle_rh = 0,
  b_paid_by_employer_pt = 0,
  b_paid_by_employer_rh = 0,
  b_paid_by_employer_dp = 0,
  b_acc_family_1_2_pt = 0,
  b_acc_family_1_2_rh = 0,
  b_acc_family_1_2_dp = 0,
  b_acc_family_3plus_pt = 0,
  b_acc_family_3plus_rh = 0,
  b_acc_family_3plus_dp = 0,
  b_acc_colleague_pt = 0,
  b_acc_colleague_rh = 0,
  b_acc_colleague_dp = 0,
  b_time_night_pt = 0,
  b_time_night_rh = 0,
  b_time_night_dp = 0,
  b_time_midday_pt = 0,
  b_time_midday_rh = 0,
  b_time_midday_dp = 0,
  b_time_afternoon_pt = 0,
  b_time_afternoon_rh = 0,
  b_time_afternoon_dp = 0,
  b_time_evening_pt = 0,
  b_time_evening_rh = 0,
  b_time_evening_dp = 0,
  b_tt_ratio_pt = 0,
  b_airport_oak_pt = 0,
  b_airport_oak_rh = 0,
  b_airport_oak_dp = 0,
  b_airport_sjc_pt = 0,
  b_airport_sjc_rh = 0,
  b_airport_sjc_dp = 0,
  b_airport_sac_pt = 0,
  b_airport_sac_rh = 0,
  b_airport_sac_dp = 0,
  b_diff_date_long_pt = 0,
  b_diff_date_long_rh = 0,
  b_diff_date_long_dp = 0,
  b_diff_date_mid_pt = 0,
  b_diff_date_mid_rh = 0,
  b_diff_date_mid_dp = 0,
  b_diff_date_unknown_pt = 0,
  b_diff_date_unknown_rh = 0,
  b_diff_date_unknown_dp = 0,
  b_l_1_pt = 0,
  b_l_1_rh = 0,
  b_l_1_dp = 0,
  b_l_2_pt = 0,
  b_l_2_rh = 0,
  b_l_2_dp = 0,
  b_l_3_pt = 0,
  b_l_3_rh = 0,
  b_l_3_dp = 0,
  b_l_4_pt = 0,
  b_l_4_rh = 0,
  b_l_4_dp = 0,
  b_l_5_pt = 0,
  b_l_5_rh = 0,
  b_l_5_dp = 0,
  a_1_const = 0,
  a_1_education_bachelorplus = 0,
  a_1_household_vehicle_2plus = 0,
  a_2_const = 0,
  a_2_income_150plus = 0,
  a_2_education_bachelorplus = 0,
  a_3_const = 0,
  a_3_gender_nonwomen = 0,
  a_3_education_bachelorplus = 0,
  a_3_household_vehicle_2plus = 0,
  a_4_const = 0,
  a_4_gender_nonwomen = 0,
  a_4_education_bachelor = 0,
  a_4_household_vehicle_1plus = 0,
  a_5_const = 0,
  a_5_age_35plus = 0,
  d_01_1 = 1,
  d_02_2 = 1,
  d_03_5 = 1,
  d_04_5 = 1,
  d_05_3 = 1,
  d_06_3 = 1,
  d_07_2 = 1,
  d_08_3 = 1,
  d_09_1 = 1,
  d_10_2 = 1,
  d_11_4 = 1,
  d_12_1 = 1,
  d_13_1 = 1,
  d_14_4 = 1,
  d_15_1 = 1,
  s_01_1 = 1,
  s_02_2 = 1,
  s_03_5 = 1,
  s_04_5 = 1,
  s_05_3 = 1,
  s_06_3 = 1,
  s_07_2 = 1,
  s_08_3 = 1,
  s_09_1 = 1,
  s_10_2 = 1,
  s_11_4 = 1,
  s_12_1 = 1,
  s_13_1 = 1,
  s_14_4 = 1,
  s_15_1 = 1,
  "0" = 0
) %>%
  head(-1)

apollo_fixed <- c()

apollo_draws <- list(
  interDrawsType = "mlhs",
  interNDraws = 1000,
  interUnifDraws = c(),
  interNormDraws = c(
    "n_1",
    "n_2",
    "n_3",
    "n_4",
    "n_5",
    "0"
  ) %>%
    head(-1),
  intraDrawsType = "",
  intraNDraws = 0,
  intraUnifDraws = c(),
  intraNormDraws = c()
)
apollo_randCoeff <- function(apollo_beta, apollo_inputs) {
  randcoeff <- list()

  randcoeff[["lv_1"]] <- n_1 +
    a_1_const +
    a_1_education_bachelorplus * (education > 1) +
    a_1_household_vehicle_2plus * (household_vehicle == 2) +
    0
  randcoeff[["lv_2"]] <- n_2 +
    a_2_const +
    a_2_income_150plus * (income == 4) +
    a_2_education_bachelorplus * (education > 1) +
    0
  randcoeff[["lv_3"]] <- n_3 +
    a_3_const +
    a_3_gender_nonwomen * (gender == 2) +
    a_3_education_bachelorplus * (education > 1) +
    a_3_household_vehicle_2plus * (household_vehicle == 2) +
    0
  randcoeff[["lv_4"]] <- n_4 +
    a_4_const +
    a_4_gender_nonwomen * (gender == 2) +
    a_4_education_bachelor * (education == 1) +
    a_4_household_vehicle_1plus * (household_vehicle > 0) +
    0
  randcoeff[["lv_5"]] <- n_5 +
    a_5_const +
    a_5_age_35plus * (age > 1) +
    0
  return(randcoeff)
}

apollo_inputs <- apollo_validateInputs()

apollo_probabilities <- function(apollo_beta, apollo_inputs, functionality = "estimate") {
  apollo_attach(apollo_beta, apollo_inputs)
  on.exit(apollo_detach(apollo_beta, apollo_inputs))

  P <- list()
  normalDensity_settings_01 <- list(outcomeNormal = A01_1, xNormal = d_01_1 * lv_1, mu = 0, sigma = s_01_1)
  normalDensity_settings_02 <- list(outcomeNormal = A01_2, xNormal = d_02_2 * lv_2, mu = 0, sigma = s_02_2)
  normalDensity_settings_03 <- list(outcomeNormal = A01_3, xNormal = d_03_5 * lv_5, mu = 0, sigma = s_03_5)
  normalDensity_settings_04 <- list(outcomeNormal = A01_4, xNormal = d_04_5 * lv_5, mu = 0, sigma = s_04_5)
  normalDensity_settings_05 <- list(outcomeNormal = A02_1, xNormal = d_05_3 * lv_3, mu = 0, sigma = s_05_3)
  normalDensity_settings_06 <- list(outcomeNormal = A02_2, xNormal = d_06_3 * lv_3, mu = 0, sigma = s_06_3)
  normalDensity_settings_07 <- list(outcomeNormal = A02_3, xNormal = d_07_2 * lv_2, mu = 0, sigma = s_07_2)
  normalDensity_settings_08 <- list(outcomeNormal = A02_5, xNormal = d_08_3 * lv_3, mu = 0, sigma = s_08_3)
  normalDensity_settings_09 <- list(outcomeNormal = A03_1, xNormal = d_09_1 * lv_1, mu = 0, sigma = s_09_1)
  normalDensity_settings_10 <- list(outcomeNormal = A03_2, xNormal = d_10_2 * lv_2, mu = 0, sigma = s_10_2)
  normalDensity_settings_11 <- list(outcomeNormal = A03_3, xNormal = d_11_4 * lv_4, mu = 0, sigma = s_11_4)
  normalDensity_settings_12 <- list(outcomeNormal = A03_4, xNormal = d_12_1 * lv_1, mu = 0, sigma = s_12_1)
  normalDensity_settings_13 <- list(outcomeNormal = A04_3, xNormal = d_13_1 * lv_1, mu = 0, sigma = s_13_1)
  normalDensity_settings_14 <- list(outcomeNormal = A04_4, xNormal = d_14_4 * lv_4, mu = 0, sigma = s_14_4)
  normalDensity_settings_15 <- list(outcomeNormal = A04_5, xNormal = d_15_1 * lv_1, mu = 0, sigma = s_15_1)

  P[["A01_1"]] <- apollo_normalDensity(normalDensity_settings_01, functionality)
  P[["A01_2"]] <- apollo_normalDensity(normalDensity_settings_02, functionality)
  P[["A01_3"]] <- apollo_normalDensity(normalDensity_settings_03, functionality)
  P[["A01_4"]] <- apollo_normalDensity(normalDensity_settings_04, functionality)
  P[["A02_1"]] <- apollo_normalDensity(normalDensity_settings_05, functionality)
  P[["A02_2"]] <- apollo_normalDensity(normalDensity_settings_06, functionality)
  P[["A02_3"]] <- apollo_normalDensity(normalDensity_settings_07, functionality)
  P[["A02_5"]] <- apollo_normalDensity(normalDensity_settings_08, functionality)
  P[["A03_1"]] <- apollo_normalDensity(normalDensity_settings_09, functionality)
  P[["A03_2"]] <- apollo_normalDensity(normalDensity_settings_10, functionality)
  P[["A03_3"]] <- apollo_normalDensity(normalDensity_settings_11, functionality)
  P[["A03_4"]] <- apollo_normalDensity(normalDensity_settings_12, functionality)
  P[["A04_3"]] <- apollo_normalDensity(normalDensity_settings_13, functionality)
  P[["A04_4"]] <- apollo_normalDensity(normalDensity_settings_14, functionality)
  P[["A04_5"]] <- apollo_normalDensity(normalDensity_settings_15, functionality)

  V <- list()
  V[["pv"]] <- 0 +
    b_availability_pv * av_pv * D01_1_1 +
    b_easeofuse_pv * av_pv * D01_1_2 +
    b_accessibility_pv * av_pv * D01_1_3 +
    b_affordability_pv * av_pv * D01_1_4 +
    b_cleanliness_pv * av_pv * D01_1_5 +
    0
  V[["pt"]] <- asc_pt +
    b_age_35_54_pt * (age == 2) +
    b_age_55plus_pt * (age == 3) +
    b_income_50_99_pt * (income == 2) +
    b_income_100_149_pt * (income == 3) +
    b_income_150plus_pt * (income == 4) +
    b_gender_nonwoman_pt * (gender == 2) +
    b_education_bachelor_pt * (education == 2) +
    b_education_graduate_pt * (education == 3) +
    b_race_whitealone_pt * whitealone +
    b_household_vehicle_1_pt * (household_vehicle == 1) +
    b_household_vehicle_2plus_pt * (household_vehicle == 2) +
    b_num_flights_lastyear_pt * num_flights_lastyear +
    b_paid_by_employer_pt * (paid_by_employer_outbound == 1) +
    b_acc_family_1_2_pt * (acc_family == 1) +
    b_acc_family_3plus_pt * (acc_family == 2) +
    b_acc_colleague_pt * (acc_colleague == 1) +
    b_time_night_pt * (time == 1) +
    b_time_midday_pt * (time == 3) +
    b_time_afternoon_pt * (time == 4) +
    b_time_evening_pt * (time == 5) +
    b_airport_oak_pt * (airport_outbound == 1) +
    b_airport_sjc_pt * (airport_outbound == 2) +
    b_airport_sac_pt * (airport_outbound == 3) +
    b_tt_ratio_pt * ratio +
    b_availability_pt * (
      (mode == "BU") * av_bu * D01_2_1 +
        (mode == "RA") * av_ra * D01_3_1 +
        (mode != "RA" & mode != "BU") *
          (av_bu * D01_2_1 + av_ra * D01_3_1) / ((av_bu & av_ra) + 1)
    ) +
    b_easeofuse_pt * (
      (mode == "BU") * av_bu * D01_2_2 +
        (mode == "RA") * av_ra * D01_3_2 +
        (mode != "RA" & mode != "BU") *
          (av_bu * D01_2_2 + av_ra * D01_3_2) / ((av_bu & av_ra) + 1)
    ) +
    b_accessibility_pt * (
      (mode == "BU") * av_bu * D01_2_3 +
        (mode == "RA") * av_ra * D01_3_3 +
        (mode != "RA" & mode != "BU") *
          (av_bu * D01_2_3 + av_ra * D01_3_3) / ((av_bu & av_ra) + 1)
    ) +
    b_accessibility_home_pt * (
      (mode == "BU") * av_bu * D01_2_4 +
        (mode == "RA") * av_ra * D01_3_4 +
        (mode != "RA" & mode != "BU") *
          (av_bu * D01_2_4 + av_ra * D01_3_4) / ((av_bu & av_ra) + 1)
    ) +
    b_affordability_pt * (
      (mode == "BU") * av_bu * D01_2_5 +
        (mode == "RA") * av_ra * D01_3_5 +
        (mode != "RA" & mode != "BU") *
          (av_bu * D01_2_5 + av_ra * D01_3_5) / ((av_bu & av_ra) + 1)
    ) +
    b_cleanliness_pt * (
      (mode == "BU") * av_bu * D01_2_6 +
        (mode == "RA") * av_ra * D01_3_6 +
        (mode != "RA" & mode != "BU") *
          (av_bu * D01_2_6 + av_ra * D01_3_6) / ((av_bu & av_ra) + 1)
    ) +
    b_diff_date_long_pt * (diff_date == 3) +
    b_diff_date_mid_pt * (diff_date == 2) +
    b_diff_date_unknown_pt * (diff_date == 0) +
    b_l_1_pt * lv_1 +
    b_l_2_pt * lv_2 +
    b_l_3_pt * lv_3 +
    b_l_4_pt * lv_4 +
    b_l_5_pt * lv_5 +
    0
  V[["rh"]] <- asc_rh +
    b_age_35_54_rh * (age == 2) +
    b_age_55plus_rh * (age == 3) +
    b_income_50_99_rh * (income == 2) +
    b_income_100_149_rh * (income == 3) +
    b_income_150plus_rh * (income == 4) +
    b_gender_nonwoman_rh * (gender == 2) +
    b_education_bachelor_rh * (education == 2) +
    b_education_graduate_rh * (education == 3) +
    b_race_whitealone_rh * whitealone +
    b_household_vehicle_1_rh * (household_vehicle == 1) +
    b_household_vehicle_2plus_rh * (household_vehicle == 2) +
    b_num_flights_lastyear_rh * num_flights_lastyear +
    b_availability_rh * av_rh * D01_4_1 +
    b_easeofuse_rh * av_rh * D01_4_2 +
    b_accessibility_rh * av_rh * D01_4_4 +
    b_cleanliness_vehicle_rh * av_rh * D01_4_5 +
    b_cleanliness_rh * av_rh * D01_4_6 +
    b_paid_by_employer_rh * (paid_by_employer_outbound == 1) +
    b_acc_family_1_2_rh * (acc_family == 1) +
    b_acc_family_3plus_rh * (acc_family == 2) +
    b_acc_colleague_rh * (acc_colleague == 1) +
    b_time_night_rh * (time == 1) +
    b_time_midday_rh * (time == 3) +
    b_time_afternoon_rh * (time == 4) +
    b_time_evening_rh * (time == 5) +
    b_airport_oak_rh * (airport_outbound == 1) +
    b_airport_sjc_rh * (airport_outbound == 2) +
    b_airport_sac_rh * (airport_outbound == 3) +
    b_diff_date_long_rh * (diff_date == 3) +
    b_diff_date_mid_rh * (diff_date == 2) +
    b_diff_date_unknown_rh * (diff_date == 0) +
    b_l_1_rh * lv_1 +
    b_l_2_rh * lv_2 +
    b_l_3_rh * lv_3 +
    b_l_4_rh * lv_4 +
    b_l_5_rh * lv_5 +
    0
  V[["dp"]] <- asc_dp +
    b_age_35_54_dp * (age == 2) +
    b_age_55plus_dp * (age == 3) +
    b_income_50_99_dp * (income == 2) +
    b_income_100_149_dp * (income == 3) +
    b_income_150plus_dp * (income == 4) +
    b_gender_nonwoman_dp * (gender == 2) +
    b_education_bachelor_dp * (education == 2) +
    b_education_graduate_dp * (education == 3) +
    b_race_whitealone_dp * whitealone +
    b_household_vehicle_1_dp * (household_vehicle == 1) +
    b_household_vehicle_2plus_dp * (household_vehicle == 2) +
    b_num_flights_lastyear_dp * num_flights_lastyear +
    b_paid_by_employer_dp * (paid_by_employer_outbound == 1) +
    b_acc_family_1_2_dp * (acc_family == 1) +
    b_acc_family_3plus_dp * (acc_family == 2) +
    b_acc_colleague_dp * (acc_colleague == 1) +
    b_time_night_dp * (time == 1) +
    b_time_midday_dp * (time == 3) +
    b_time_afternoon_dp * (time == 4) +
    b_time_evening_dp * (time == 5) +
    b_airport_oak_dp * (airport_outbound == 1) +
    b_airport_sjc_dp * (airport_outbound == 2) +
    b_airport_sac_dp * (airport_outbound == 3) +
    b_diff_date_long_dp * (diff_date == 3) +
    b_diff_date_mid_dp * (diff_date == 2) +
    b_diff_date_unknown_dp * (diff_date == 0) +
    b_l_1_dp * lv_1 +
    b_l_2_dp * lv_2 +
    b_l_3_dp * lv_3 +
    b_l_4_dp * lv_4 +
    b_l_5_dp * lv_5 +
    0

  mnl_settings <- list(
    alternatives = c(pv = 1, pt = 2, rh = 3, dp = 4),
    avail = list(pv = 1, pt = 1, rh = 1, dp = 1),
    choiceVar = mode_id,
    utilities = V
  )

  P[["choice"]] <- apollo_mnl(mnl_settings, functionality)

  P <- apollo_combineModels(P, apollo_inputs, functionality)
  P <- apollo_avgInterDraws(P, apollo_inputs, functionality)
  P <- apollo_prepareProb(P, apollo_inputs, functionality)
  return(P)
}

model <- apollo_estimate(apollo_beta, apollo_fixed, apollo_probabilities, apollo_inputs)

apollo_modelOutput(model, modelOutput_settings = list(printPVal = 2))
apollo_saveOutput(model, saveOutput_settings = list(printPVal = 2))

apollo_sink()

model <- apollo_loadModel(
  file.path("output", "iclv", model_name)
)

output_df <- apollo_modelOutput(
  model,
  modelOutput_settings = list(
    printPVal = 2
  )
)

write_csv(
  output_df %>%
    as.data.frame() %>%
    .[, c(1, 4)] %>%
    tibble() %>%
    mutate(
      row_names = rownames(output_df)
    ) %>%
    select(
      row_names,
      everything()
    ) %>%
    as.data.frame(),
  file = file.path("output", "iclv", paste0(model_name, ".csv")),
)
