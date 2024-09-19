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
# Cond. on pid2 == Democrat, Pr(incongruity == 1) is 12.4%
# Cond. on pid2 == Democrat, Pr(incongruity == 1) is 12.8%
# Cond. on pid2 == Democrat, Pr(incongruity == 1) is 9%
# Cond. on pid2 == Democrat, Pr(incongruity == 1) is 7.1%
# Cond. on pid2 == Democrat, Pr(incongruity == 1) is 8.2%

temp <- ces_final %>%
  map(~ pretty_condprob(.x, "incongruity", 1, "pid2", "Republican"))

## Note that these percentages take NA into account!
# Cond. on pid2 == Republican, Pr(incongruity == 1) is 15.3%
# Cond. on pid2 == Republican, Pr(incongruity == 1) is 16%
# Cond. on pid2 == Republican, Pr(incongruity == 1) is 18.2%
# Cond. on pid2 == Republican, Pr(incongruity == 1) is 17%
# Cond. on pid2 == Republican, Pr(incongruity == 1) is 17.4%

## Are they statistically different? -------------------------------------------
## No evidence to reject the null in 2014: p-value = 0.2478
## In all other years, Republicans are more likely to be incongruent via
## a simple t-test (when other variables are accounted for, 2014 also)
ces_final %>%
  map(~ t.test(.x$incongruity ~ .x$pid2))

# What determines incongruity? =================================================
lm_incongruity <- ces_final %>%
  map(
    ~ lm(
        incongruity ~ pid2 +
          pid_strength + newsint + gender + age + race + educ + religion +
          media_tv + media_newspaper + state + income,
        data = .x %>%
          ## 437 entries from 2022
          filter(gender != "Other")
      )
  )
lm_incongruity %>% map(summary)
lm_incongruity <- lm_incongruity %>%
  imap(
    ~ {
      names(.x$coefficients) <-
        tibble(term = names(.x$coefficients)) %>%
        rename_lmterm() %>%
        .$term
      return(.x)
    }
  ) %>%
  imap(
    ~ list(
      model = .x,
      se_robust = coeftest(.x, vcov = vcovHC(.x, type = "HC0"))[, "Std. Error"]
    )
  )


stargazer(
  lm_incongruity %>% map("model"),
  type = "text",
  column.labels = c("2014", "2016", "2018", "2020", "2022"),
  dep.var.caption = "Incongruity",
  ## skip dep.var.labels
  dep.var.labels.include = FALSE,
  omit = "^state",
  ## res. std. error and f-stat omit
  omit.stat = c("ser", "f"),
  model.numbers = FALSE
)

## Report models in list but skip all variables that start with "state"
stargazer(
  lm_incongruity,
  type = "text",
  title = "Determinants of Incongruity",
  column.labels = c("2014", "2016", "2018", "2020", "2022"),
  omit = "^state",
  dep.var.caption = "Incongruity",
  dep.var.labels.include = FALSE,
  dep.var.labels = "Incongruity",
  model.numbers = FALSE
)

# Does incongruity affect participation? =======================================
## (1) Turnout -----------------------------------------------------------------
## Mixed results on the interaction term; mostly non-significant except for 2020
## Incongruity itself matters in all years
ces_final %>%
  map(
    ~ summary(
      lm(
        as.numeric(participation_turnout) ~ incongruity * pid2 +
          pid_strength + newsint + gender + age + race + educ + religion +
          media_tv + media_newspaper + state + income,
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
          pid_strength + newsint + gender + age + race + educ + religion +
          media_tv + media_newspaper + state + income,
        data = .x
      )
    )
  )

## (3) Potentially others
