source(here::here("R", "utilities.R"))

# Setup ========================================================================
load(here("data", "tidy", "ces_final.Rda"))
crosswalk <- read_excel(here("data", "raw", "ces_variables_crosswalk.xlsx")) %>%
  clean_names()
names(crosswalk) <- gsub("x", "yr", gsub("_0", "", names(crosswalk)))

# Descriptives =================================================================
## Roughly 16-20% regardless of partisan affiliation ---------------------------
ces_final %>%
  map(~ round(prop.table(table(.x$incongruity)), digits = 2))

ces_final %>%
  map(~ round(prop.table(table(.x$incongruity, .x$pid2)), digits = 2))

## Conditional probability statements by partisanship? -------------------------
temp <- ces_final %>%
  map(~ pretty_condprob(.x, "incongruity", 1, "pid2", "Democrat"))

## Note that these percentages take NA into account!
# Cond. on pid2 == Democrat, Pr(incongruity == 1) is 12.5%
# Cond. on pid2 == Democrat, Pr(incongruity == 1) is 13%
# Cond. on pid2 == Democrat, Pr(incongruity == 1) is 9%
# Cond. on pid2 == Democrat, Pr(incongruity == 1) is 7.3%
# Cond. on pid2 == Democrat, Pr(incongruity == 1) is 8.5%

temp <- ces_final %>%
  map(~ pretty_condprob(.x, "incongruity", 1, "pid2", "Republican"))

## Note that these percentages take NA into account!
# Cond. on pid2 == Republican, Pr(incongruity == 1) is 14.2%
# Cond. on pid2 == Republican, Pr(incongruity == 1) is 15%
# Cond. on pid2 == Republican, Pr(incongruity == 1) is 15.9%
# Cond. on pid2 == Republican, Pr(incongruity == 1) is 16.2%
# Cond. on pid2 == Republican, Pr(incongruity == 1) is 16.3%

## Are they statistically different? -------------------------------------------
## Democrats were higher in 2014 (p = 0.0318)
## Almost comparable in 2016 (p = 0.0763)
## Republicans were higher in 2018, 2020, and 2022 (p < 2.2e-16)
## Dynamics change?
ces_final %>%
  map(~ t.test(.x$incongruity ~ .x$pid2))

# What determines incongruity? =================================================
ces_final %>%
  map(
    ~ summary(
      lm(
        incongruity ~ pid2 + pid_strength + 
          newsint + gender + birthyr + educ + race + 
          state + income + religion,
        data = .x
      )
    )
  )

# Does incongruity affect participation? =======================================
## (1) Turnout -----------------------------------------------------------------
## Mixed results on the interaction term; mostly non-significant except for 2020
## Incongruity itself matters, but not in 2016?
ces_final %>%
  map(
    ~ summary(
      lm(
        as.numeric(participation_turnout) ~ incongruity * pid2 + 
          pid_strength + newsint + gender + birthyr + educ + race + 
          state + income + religion,
        data = .x
      )
    )
  )

## (2) Donation ----------------------------------------------------------------
## Mixed results
ces_final %>%
  map(
    ~ summary(
      lm(
        as.numeric(participation_donate) ~ incongruity * pid2 + 
          pid_strength + newsint + gender + birthyr + educ + race + 
          state + income + religion,
        data = .x
      )
    )
  )

## (3) Potentially others
