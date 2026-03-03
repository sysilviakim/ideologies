source(here::here("R", "utilities.R"))

# Setup ========================================================================
## File variable name crosswalk
crosswalk <- read_excel(here("data", "raw", "ces_variables_crosswalk.xlsx")) %>%
  clean_names()
names(crosswalk) <- gsub("x", "yr", gsub("_0", "", names(crosswalk)))
assert_that(nrow(crosswalk) > 100)

## File names by year, 2006--2024
ces_list <- list(
  yr2006 = "cces_2006_common.dta",
  yr2008 = "cces_2008_common.dta",
  yr2010 = "cces_2010_common_validated.dta",
  yr2012 = "CCES12_Common_VV.dta",
  yr2014 = "CCES14_Common_Content_Validated.dta",
  yr2016 = "CCES16_Common_OUTPUT_Feb2018_VV.dta",
  yr2018 = "cces18_common_vv.dta",
  yr2020 = "CES20_Common_OUTPUT_vv.dta",
  yr2022 = "CCES22_Common_OUTPUT_vv_topost.dta",
  yr2024 = "CCES24_Common_OUTPUT_vv_topost_final.dta"
)

## Weight variable names by year (for survey weighting)
weight_vars <- list(
  yr2014 = "weight",
  yr2016 = "commonweight",
  yr2018 = "commonweight",
  yr2020 = "commonweight",
  yr2022 = "commonweight",
  yr2024 = "commonweight"
)

## Is it worth pursuing all years available? Issues change
## 2006--2024: none remains on issues
crosswalk[complete.cases(crosswalk %>% select(-questions)), ]

## Some issues to be merged before using complete.cases()
crosswalk <- bind_rows(
  crosswalk %>% filter(is.na(merge)),
  crosswalk %>%
    filter(!is.na(merge)) %>%
    filter(merge != "x") %>%
    ## If "merge" column contains a, b, c, or d, merge the rows
    group_by(merge, category) %>%
    ## Important: if two rows with the same merge value,
    ## prioritize the first row
    summarise(
      across(
        -c(variable, questions),
        ## If first row is not empty, keep only the first row's value
        ## If first row is empty, keep the second row's value
        ~ if_else(.x[1] == "NANA" | .x[1] == "NA" | is.na(.x[1]), .x[2], .x[1])
      )
    ) %>%
    ## Hardcode variable summary
    mutate(
      ## Must put these decisions into words in the Appendix
      variable = case_when(
        yr2022 == "CC22_331b" ~ "Increase border patrols",
        yr2022 == "CC22_331a" ~ "Grant legal status to illegal immigrants",
        yr2022 == "CC22_332f" ~ "Unconditionally ban abortion",
        yr2022 == "CC22_330a" ~ "Prohibit publishing gun owners' ID"
      )
    )
)

## 2014--2024: last six elections, seven issues (+1 immigration = eight issues)
indices <- crosswalk %>%
  select(-matches("06|08|10|12"), -questions, -merge) %>%
  ## filter(!(category %in% c("Demographics", "Politics", "Participation"))) %>%
  complete.cases()

## Keep minimum wage by overriding indices
indices[which(crosswalk$variable == "Raise minimum wage")] <- TRUE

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
  imap(~ {
    if (.y == "yr2024") {
      read_dta(here("data", "raw", .x), encoding = "latin1")
    } else {
      read_dta(here("data", "raw", .x))
    }
  })

# Rename and keep only necessary variables =====================================
ces_succinct <- ces_data %>%
  imap(
    ~ .x %>%
      select(setdiff(!!crosswalk[[.y]], NA), !!weight_vars[[.y]]) %>%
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
        immigration_legal = crosswalk %>%
          filter(variable == "Grant legal status to illegal immigrants") %>%
          .[[.y]],
        abortion_unconditional = crosswalk %>%
          filter(variable == "Unconditionally allow abortion") %>%
          .[[.y]],
        # abortion_insurance = crosswalk %>%
        #  filter(variable == "Coverage of abortion in insurance plan") %>%
        #  .[[.y]],
        # abortion_expenditure = crosswalk %>%
        #  filter(variable == "Expenditure of funds for abortion") %>%
        #  .[[.y]],
        environment_emissions = crosswalk %>%
          filter(variable == "Regulate carbon dioxide emissions") %>%
          .[[.y]],
        environment_renewable = crosswalk %>%
          filter(variable == "Renewable fuels") %>%
          .[[.y]],
        environment_clean = crosswalk %>%
          filter(variable == "Clean Air act & Clean Water Act") %>%
          .[[.y]],
        # environment_efficiency = crosswalk %>%
        #  filter(variable == "Average fuel efficiency for cars") %>%
        #  .[[.y]],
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
          .[[.y]],
        ## Extra, not complete.cases
        minimum_wage = if (!.y %in% c("yr2014", "yr2024")) {
          crosswalk %>%
            filter(variable == "Raise minimum wage") %>%
            .[[.y]]
        } else {
          NULL
        },
        ## Survey weight
        weight = !!weight_vars[[.y]]
      ) # %>%
    ## Let's not use this
    # select(-participation_turnout_past)
  )

## All renamed?
# temp <- ces_succinct %>%
#   imap(~ tibble(!!.y := names(.x)))
# temp$yr2014 <- bind_rows(temp$yr2014, tibble(yr2014 = NA))
# bind_cols(temp) %>% View()

# Unify the variable coding ====================================================
## i.e., does a "1" in CC22_332a equal a "1" in CC18_321a?
## Otherwise, recode so that it's unified

# ces_succinct$yr2018 <- ces_succinct$yr2018 %>%
#   mutate(
#     ## CC18_415b
#     ## Raise the average fuel efficiency for all cars and trucks in the US
#     ## 2018 version: Lower the required fuel efficiency
#     ## for the average automobile from 35 mpg to 25 mpg
#     environment_efficiency =
#       if_else(environment_efficiency == 1, 2, 1)
#     ## CC18_320a
#     ## Prohibit state and local governments from publishing the
#     ## names and addresses of all gun owners
#     ## 2018 version: Background checks for all sales,
#     ## including at gun shows and over the Internet
#     # gun_background_check =
#     #   if_else(gun_background_check == 1, 2, 1)
#   )
#
# assert_that(
#   sum(ces_succinct$yr2018$environment_efficiency == "1", na.rm = TRUE) ==
#     sum(ces_data$yr2018$CC18_415b == 2, na.rm = TRUE)
# )

## Try this for all years to detect immediately weird cases
## Most issues are consistently 1 = Yes/Support, 2 = No/Oppose
ces_succinct$yr2014 %>%
  select(
    -gender, -birthyr, -educ, -race, -state, -income, -religion, -pid7, -ideo7
  ) %>%
  map(~ table(.x))

ces_succinct <- ces_succinct %>%
  imap(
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
              "immigration|military|gun|police|tax|trade|wage"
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
        age = as.numeric(gsub("yr", "", .y)) - birthyr,
        educ = as_factor(educ),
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
        income = as_factor(income),
        ## Precision issue in income variable over the years
        income = case_when(
          grepl("10,000|20,000|30,000|40,000", income) ~ "Less than 50k",
          grepl("50,000|60,000|70,000|80,000|90,000", income) ~
            "50k to 100k",
          grepl("100,000|120,000", income) ~ "100k to 150k",
          grepl("150,000|200,000|250,000|350,000|500,000", income) ~
            "150k or more",
          TRUE ~ income
        ),
        income = factor(
          income,
          levels = c(
            "Less than 50k", "50k to 100k", "100k to 150k", "150k or more",
            "Prefer not to say"
          )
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
        pid7 = as_factor(pid7),
        ideo7 = as_factor(ideo7),
        newsint = as_factor(newsint),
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
          grepl("Republican", pid7) ~ "Republican"
        ),
        pid3 = case_when(
          grepl("Democrat", pid7) ~ "Democrat",
          grepl("Republican", pid7) ~ "Republican",
          TRUE ~ "Independent"
        ),
        pid3 = factor(
          pid3,
          levels = c("Independent", "Democrat", "Republican")
        ),
        symbolic = case_when(
          grepl("Liberal", ideo7) ~ "Liberal",
          grepl("Conservative", ideo7) ~ "Conservative"
        ),
        pid_strength = case_when(
          grepl("Strong", pid7) ~ "Strong",
          grepl("Not very strong", pid7) ~ "Not very strong",
          grepl("Lean", pid7) ~ "Lean",
          TRUE ~ "Independent"
        ),
        pid_strength = factor(
          pid_strength,
          levels = c("Independent", "Lean", "Not very strong", "Strong")
        ),
        ## Directly using haven::labelled
        state = as_factor(state)
      ) %>%
      ## Strip haven label metadata from any remaining labelled columns
      ## (e.g. votereg, participation_turnout_past, birthyr) so bind_rows()
      ## never sees conflicting value-label dictionaries across years.
      ## zap_labels keeps the underlying type (dbl/int) rather than forcing
      ## a factor, which would conflict with years where the column is plain
      ## numeric.
      mutate(across(where(haven::is.labelled), haven::zap_labels))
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

# Cache processed crosswalk for downstream scripts
save(crosswalk, file = here("data", "tidy", "crosswalk.Rda"))
