source(here::here("R", "utilities.R"))

# Setup ========================================================================
## File variable name crosswalk
crosswalk <- read_excel(here("data", "raw", "ces_variables_crosswalk.xlsx")) %>%
  clean_names() %>%
  filter(
    !(
      variable %in%
        ## Vague entries that will not be able to work with dplyr::select
        c(
          "Healthcare", "Immigration", "Abortion", "Environment", "Gun control",
          "Pol participation", "Money donate"
        )
    )
  )
names(crosswalk) <- gsub("x", "yr", gsub("_0", "", names(crosswalk)))

## File names by year, 2006--2022
ces_list <- list(
  yr2006 = "cces_2006_common.dta",
  yr2008 = "cces_2008_common.dta",
  yr2010 = "cces_2010_common_validated.dta",
  yr2012 = "CCES12_Common_VV.dta",
  yr2014 = "CCES14_Common_Content_Validated.dta",
  yr2016 = "CCES16_Common_OUTPUT_Feb2018_VV.dta",
  yr2018 = "cces18_common_vv.dta",
  yr2020 = "CES20_Common_OUTPUT_vv.dta",
  yr2022 = "CCES22_Common_OUTPUT_vv_topost.dta"
)

## Is it worth pursuing all years available? Issues change
## 2006--2022: none remains
crosswalk[complete.cases(crosswalk), ]

## 2014--2022: last five elections
crosswalk <-
  crosswalk[complete.cases(crosswalk %>% select(-matches("06|08|10|12"))), ] %>%
  select(-matches("06|08|10|12"))
## (1) Repeal ACA,
## (2) Ban assault rifles,
## (3) Obtain concealed-carry permit,
## (4) Unconditionally allow abortion,
## (5) Coverage of abortion in insurance plan,
## (6) Expenditure of funds for abortion

# Export all into a single list ================================================
ces_data <- ces_list %>%
  keep(~ !grepl("06|08|10|12", .x)) %>%
  map(~ read_dta(here("data", "raw", .x)))

# Rename and keep only necessary variables =====================================
ces_succinct <- ces_data %>%
  imap(
    ~ .x %>%
      select(!!crosswalk[[.y]]) %>%
      rename(
        gender := crosswalk %>% filter(variable == "Gender") %>% .[[.y]],
        birthyr := crosswalk %>% filter(variable == "Age") %>% .[[.y]],
        educ := crosswalk %>% filter(variable == "Education") %>% .[[.y]],
        race := crosswalk %>% filter(variable == "Race") %>% .[[.y]],
        state := crosswalk %>% filter(variable == "State") %>% .[[.y]],
        income := crosswalk %>% filter(variable == "Income") %>% .[[.y]],
        religion := crosswalk %>% filter(variable == "Religion") %>% .[[.y]],
        pid7 := crosswalk %>%
          filter(variable == "7-point Party ID") %>%
          .[[.y]],
        ideo7 := crosswalk %>%
          filter(variable == "7-point Ideology") %>%
          .[[.y]],
        health_repeal_aca := crosswalk %>%
          filter(variable == "Repeal Affordable Care Act") %>%
          .[[.y]],
        gun_ban_assault_rifles = crosswalk %>%
          filter(variable == "Ban assault rifles") %>%
          .[[.y]],
        gun_concealed_carry_permit = crosswalk %>%
          filter(variable == "Obtain concealed-carry permit easily") %>%
          .[[.y]],
        abortion_unconditional = crosswalk %>%
          filter(variable == "Uncondtionally allow abortion") %>%
          .[[.y]],
        abortion_insurance = crosswalk %>%
          filter(variable == "Coverage of abortion in insurance plan") %>%
          .[[.y]],
        abortion_expenditure = crosswalk %>%
          filter(variable == "Expenditure of funds for abortion") %>%
          .[[.y]],
        turnout = crosswalk %>%
          filter(variable == "Turnout") %>%
          .[[.y]],
        political_interest = crosswalk %>%
          filter(variable == "Political interest") %>%
          .[[.y]]
      )
  )
save(ces_succinct, file = here("data", "tidy", "ces_succinct.Rda"))

## All renamed?
ces_succinct %>% imap(~ tibble(!!.y := names(.x))) %>% bind_cols() %>% View()

# Unify the variable coding ====================================================
## i.e., does a "1" in CC22_332a equal a "1" in CC18_321a? 
## Otherwise, recode so that it's unified


