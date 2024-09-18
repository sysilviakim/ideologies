source(here::here("R", "utilities.R"))

# Setup ========================================================================
## File variable name crosswalk
crosswalk <- read_excel(here("data", "raw", "ces_variables_crosswalk.xlsx")) %>%
  clean_names()
names(crosswalk) <- gsub("x", "yr", gsub("_0", "", names(crosswalk)))
assert_that(nrow(crosswalk) > 100)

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
## 2006--2022: none remains on issues
crosswalk[complete.cases(crosswalk %>% select(-questions)), ]

## 2014--2022: last five elections, twelve issues
indices <- crosswalk %>%
  select(-matches("06|08|10|12"), -questions, -merge) %>%
  ## filter(!(category %in% c("Demographics", "Politics", "Participation"))) %>%
  complete.cases()
crosswalk_old <- crosswalk

crosswalk <- crosswalk %>%
  ## filter(!(category %in% c("Demographics", "Politics", "Participation"))) %>%
  .[indices, ] %>%
  select(-matches("06|08|10|12")) %>%
  ## Don't use these variables
  filter(!(!is.na(merge) & merge == "x"))
crosswalk
crosswalk %>%
  filter(!(category %in% c("Demographics", "Politics", "Participation")))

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
        media_tv := crosswalk %>%
          filter(variable == "Watched TV news") %>%
          .[[.y]],
        media_newspaper := crosswalk %>%
          filter(variable == "Read a newspaper") %>%
          .[[.y]],
        media_radio := crosswalk %>%
          filter(variable == "Listened to radio news") %>%
          .[[.y]],
        media_none := crosswalk %>%
          filter(variable == "None of these") %>%
          .[[.y]],
        pid7 := crosswalk %>%
          filter(variable == "7-point Party ID") %>%
          .[[.y]],
        ideo7 := crosswalk %>%
          filter(variable == "7-point Ideology") %>%
          .[[.y]],
        political_interest = crosswalk %>%
          filter(variable == "Political interest") %>%
          .[[.y]],
        health_repeal_aca := crosswalk %>%
          filter(variable == "Repeal entire Affordable Care Act") %>%
          .[[.y]],
        gun_ban_rifles = crosswalk %>%
          filter(variable == "Ban assault rifles") %>%
          .[[.y]],
        gun_concealed_carry = crosswalk %>%
          filter(variable == "Obtain concealed-carry permit easily") %>%
          .[[.y]],
        abortion_unconditional = crosswalk %>%
          filter(variable == "Unconditionally allow abortion") %>%
          .[[.y]],
        abortion_emergency = crosswalk %>%
          filter(variable == "Only in emergency situation") %>%
          .[[.y]],
        abortion_20weeks = crosswalk %>%
          filter(variable == "Prohibit all after 20w") %>%
          .[[.y]],
        abortion_insurance = crosswalk %>%
          filter(variable == "Coverage of abortion in insurance plan") %>%
          .[[.y]],
        abortion_expenditure = crosswalk %>%
          filter(variable == "Expenditure of funds for abortion") %>%
          .[[.y]],
        environment_emissions = crosswalk %>%
          filter(variable == "Regulate carbon dioxide emissions") %>%
          .[[.y]],
        environment_renewable = crosswalk %>%
          filter(variable == "Renewable fuels") %>%
          .[[.y]],
        environment_clean = crosswalk %>%
          filter(variable == "Clean Air act & Clean Water Act") %>%
          .[[.y]],
        environment_efficiency = crosswalk %>%
          filter(variable == "Average fuel efficiency for cars") %>%
          .[[.y]],
        participation_turnout = crosswalk %>%
          filter(variable == "General election turnout") %>%
          .[[.y]],
        participation_turnout_past = crosswalk %>%
          filter(variable == "Past turnout") %>%
          .[[.y]],
        participation_meetings = crosswalk %>%
          filter(variable == "Attend local political meetings") %>%
          .[[.y]],
        participation_sign = crosswalk %>%
          filter(variable == "Put up a political sign") %>%
          .[[.y]],
        participation_campaign = crosswalk %>%
          filter(variable == "Work for a candidate or campaign") %>%
          .[[.y]],
        participation_donate = crosswalk %>%
          filter(variable == "Money donate") %>%
          .[[.y]]
      ) %>%
      ## Let's not use this
      select(-participation_turnout_past)
  )

## All renamed?
ces_succinct %>%
  imap(~ tibble(!!.y := names(.x))) %>%
  bind_cols() %>%
  View()

# Unify the variable coding ====================================================
## i.e., does a "1" in CC22_332a equal a "1" in CC18_321a?
## Otherwise, recode so that it's unified

## Raise the average fuel efficiency for all cars and trucks in the US
## 2018 version: Lower the required fuel efficiency 
## for the average automobile from 35 mpg to 25 mpg
ces_succinct$yr2018 <- ces_succinct$yr2018 %>%
  mutate(
    ## CC18_415b
    environment_efficiency = 
      if_else(environment_efficiency == 1, 2, 1)
  )

assert_that(
  sum(ces_succinct$yr2018$environment_efficiency == "1", na.rm = TRUE) == 
    sum(ces_data$yr2018$CC18_415b == 2, na.rm = TRUE)
)

## Try this for all years to detect immediately weird cases
## Most issues are consistently 1 = Yes/Support, 2 = No/Oppose
ces_succinct$yr2014 %>%
  select(
    -gender, -birthyr, -educ, -race, -state, -income, -religion, -pid7, -ideo7
  ) %>%
  map(~ table(.x))

ces_succinct <- ces_succinct %>%
  map(
    ~ .x %>%
      mutate(
        ## Participation -------------------------------------------------------
        ## Fortunately, turnout variable never changed; convert to binary
        participation_turnout = if_else(participation_turnout == 5, 1, 0),
        participation_turnout = factor(
          participation_turnout,
          levels = c(1, 0),
          labels = c("Voted", "Not Voted")
        ),
        across(
          matches("^participation_") & !matches("turnout"),
          ~ factor(
            .x,
            levels = c(1, 2),
            labels = c("Participated", "Not")
          )
        ),
        ## Issues --------------------------------------------------------------
        across(
          matches(
            paste0(
              "abortion|affirmative|environment|marriage|gun|health|",
              "immigration|military|gun|police|tax|trade"
            )
          ),
          ~ factor(
            .x,
            levels = c(1, 2),
            labels = c("Support", "Oppose")
          )
        ),
        ## Demographics --------------------------------------------------------
        gender = factor(
          gender,
          levels = c(1, 2, 3, 4),
          labels = c("Man", "Woman", "Other", "Other")
        ),
        ## birth year
        educ = factor(
          educ,
          levels = unname(attributes(ces_succinct$yr2014$educ)$labels),
          labels = names(attributes(ces_succinct$yr2014$educ)$labels)
        ),
        race = case_when(
          race == 1 ~ "White",
          race == 2 ~ "Black",
          race == 3 ~ "Hispanic/Latino",
          race == 4 ~ "Asian",
          race > 4 ~ "Other"
        ),
        race = factor(
          race,
          levels = c("White", "Black", "Hispanic/Latino", "Asian", "Other")
        ),
        income = factor(
          income,
          levels = unname(attributes(ces_succinct$yr2014$income)$labels),
          labels = names(attributes(ces_succinct$yr2014$income)$labels)
        ),
        religion = case_when(
          religion == 1 ~ "Protestant",
          religion == 2 ~ "Catholic",
          religion == 5 ~ "Jewish",
          TRUE ~ "Other"
        ),
        religion = factor(
          religion,
          levels = c("Protestant", "Catholic", "Jewish", "Other")
        ),
        pid7 = factor(
          pid7,
          levels = unname(attributes(ces_succinct$yr2014$pid7)$labels),
          labels = names(attributes(ces_succinct$yr2014$pid7)$labels)
        ),
        ideo7 = factor(
          ideo7,
          levels = unname(attributes(ces_succinct$yr2014$ideo7)$labels),
          labels = names(attributes(ces_succinct$yr2014$ideo7)$labels)
        ),
        newsint = factor(
          newsint,
          levels = unname(attributes(ces_succinct$yr2014$newsint)$labels),
          labels = names(attributes(ces_succinct$yr2014$newsint)$labels)
        ),
        media_tv = factor(
          media_tv,
          levels = c(1, 2, 8, 9),
          labels = c("Watched TV", "Not", "Skipped", "Skipped")
        ),
        media_newspaper = factor(
          media_newspaper,
          levels = c(1, 2, 8, 9),
          labels = c("Read Newspaper", "Not", "Skipped", "Skipped")
        ),
        media_radio = factor(
          media_radio,
          levels = c(1, 2, 8, 9),
          labels = c("Listened to Radio", "Not", "Skipped", "Skipped")
        ),
        media_none = factor(
          media_none,
          levels = c(1, 2, 8, 9),
          labels = 
            c("No Media Exposure", "Some Media Exposure", "Skipped", "Skipped")
        ),
        pid2 = case_when(
          grepl("Democrat", pid7) ~ "Democrat",
          grepl("Republican", pid7) ~ "Republican",
          TRUE ~ NA
        ),
        symbolic = case_when(
          grepl("Liberal", ideo7) ~ "Liberal",
          grepl("Conservative", ideo7) ~ "Conservative"
        ),
        pid_strength = case_when(
          grepl("Strong", pid7) ~ "Strong",
          grepl("Not very strong", pid7) ~ "Not very strong",
          grepl("Lean", pid7) ~ "Lean"
        ),
        pid_strength = factor(
          pid_strength,
          levels = c("Strong", "Not very strong", "Lean")
        )
      )
  ) %>%
  ## Drop unused factor levels
  map(droplevels)

## Sanity check
ces_succinct$yr2014 %>%
  select(
    -gender, -birthyr, -educ, -race, -state, -income, -religion, -pid7, -ideo7
  ) %>%
  map(~ table(.x))

save(ces_succinct, file = here("data", "tidy", "ces_succinct.Rda"))
