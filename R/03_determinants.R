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
  map(~ round(prop.table(table(.x$incongruity, .x$pid3)), digits = 2))

## Conditional probability statements by partisanship? -------------------------
temp <- ces_final %>%
  map(~ pretty_condprob(.x, "incongruity", 1, "pid3", "Democrat"))

## Note that these percentages take NA into account!
# Cond. on pid3 == Democrat, Pr(incongruity == 1) is 12.6%
# Cond. on pid3 == Democrat, Pr(incongruity == 1) is 12.9%
# Cond. on pid3 == Democrat, Pr(incongruity == 1) is 9%
# Cond. on pid3 == Democrat, Pr(incongruity == 1) is 7.3%
# Cond. on pid3 == Democrat, Pr(incongruity == 1) is 8.8%

temp <- ces_final %>%
  map(~ pretty_condprob(.x, "incongruity", 1, "pid3", "Republican"))

## Note that these percentages take NA into account!
# Cond. on pid3 == Republican, Pr(incongruity == 1) is 14%
# Cond. on pid3 == Republican, Pr(incongruity == 1) is 14.2%
# Cond. on pid3 == Republican, Pr(incongruity == 1) is 19.2%
# Cond. on pid3 == Republican, Pr(incongruity == 1) is 16.9%
# Cond. on pid3 == Republican, Pr(incongruity == 1) is 19.1%

temp <- ces_final %>%
  map(~ pretty_condprob(.x, "incongruity", 1, "pid3", "Independent"))
# Cond. on pid3 == Independent, Pr(incongruity == 1) is 12.9%
# Cond. on pid3 == Independent, Pr(incongruity == 1) is 11.2%
# Cond. on pid3 == Independent, Pr(incongruity == 1) is 12.5%
# Cond. on pid3 == Independent, Pr(incongruity == 1) is 10.1%
# Cond. on pid3 == Independent, Pr(incongruity == 1) is 10.9%

## Are they statistically different? -------------------------------------------
## No evidence to reject the null in 2014: p-value = 0.2478
## In all other years, Republicans are more likely to be incongruent via
## a simple t-test (when other variables are accounted for, 2014 also)
ces_final %>%
  map(~ .x %>% filter(pid3 != "Independent")) %>%
  map(~ t.test(.x$incongruity ~ .x$pid3))

# What determines incongruity? =================================================
lm_incongruity <- ces_final %>%
  map(
    ~ lm(
      incongruity ~ pid3 +
        pid_strength + newsint + gender + age + race + educ + religion +
        media_tv + media_newspaper + state + income,
      data = .x ## %>%
      ## 437 entries from 2022
      ## filter(gender != "Other")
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
  column.labels = c("2014", "2016", "2018", "2020", "2022"),
  dep.var.caption = "Incongruity",
  ## skip dep.var.labels
  dep.var.labels.include = FALSE,
  omit = c("^state", "Constant", "Strong partisan"),
  digits = 3,
  float = FALSE,
  ## res. std. error and f-stat omit
  omit.stat = c("ser", "f"),
  model.numbers = FALSE,
  star.cutoffs = c(0.05, 0.01, 0.001),
  header = FALSE,
  no.space = TRUE,
  out = here("tab", "lm_incongruity.tex")
)

# Does incongruity affect participation? =======================================
## (1) Turnout -----------------------------------------------------------------
## Mixed results on the interaction term; mostly non-significant except for 2020
## Incongruity itself matters in all years
lm_turnout <- ces_final %>%
  map(
    ~ lm(
      participation_turnout ~ incongruity * pid3 +
        pid_strength + newsint + gender + age + race + educ + religion +
        media_tv + media_newspaper + state + income,
      data = .x %>%
        mutate(
          participation_turnout = case_when(
            participation_turnout == "Voted" ~ 1,
            participation_turnout == "Not Voted" ~ 0
          )
        )
    )
  )
lm_turnout %>% map(summary)
lm_turnout <- lm_turnout %>%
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
  lm_turnout %>% map("model"),
  column.labels = c("2014", "2016", "2018", "2020", "2022"),
  dep.var.caption = "General Election Turnout",
  dep.var.labels.include = FALSE,
  omit = c("^state", "Constant", "Strong partisan"),
  digits = 3,
  float = FALSE,
  omit.stat = c("ser", "f"),
  model.numbers = FALSE,
  star.cutoffs = c(0.05, 0.01, 0.001),
  header = FALSE,
  no.space = TRUE,
  order = c(
    c("(Intercept)", "Incongruity", "Republican"),
    "Incongruity x Republican",
    setdiff(
      names(lm_turnout$yr2022$model$coefficients),
      c("(Intercept)", "Incongruity", "Republican", "Incongruity x Republican")
    )
  ),
  out = here("tab", "lm_turnout.tex")
)

## (2) Donation ----------------------------------------------------------------
## Mixed results
lm_donate <- ces_final %>%
  map(
    ~ lm(
      participation_donate ~ incongruity * pid3 +
        pid_strength + newsint + gender + age + race + educ + religion +
        media_tv + media_newspaper + state + income,
      data = .x %>%
        mutate(
          participation_donate = case_when(
            participation_donate == "Participated" ~ 1,
            participation_donate == "Not" ~ 0
          )
        )
    )
  )
lm_donate %>% map(summary)
lm_donate <- lm_donate %>%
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
  lm_donate %>% map("model"),
  column.labels = c("2014", "2016", "2018", "2020", "2022"),
  dep.var.caption = "Political Contribution",
  dep.var.labels.include = FALSE,
  omit = c("^state", "Constant", "Strong partisan"),
  digits = 3,
  float = FALSE,
  omit.stat = c("ser", "f"),
  model.numbers = FALSE,
  star.cutoffs = c(0.05, 0.01, 0.001),
  header = FALSE,
  no.space = TRUE,
  order = c(
    c("(Intercept)", "Incongruity", "Republican"),
    "Incongruity x Republican",
    setdiff(
      names(lm_donate$yr2022$model$coefficients),
      c("(Intercept)", "Incongruity", "Republican", "Incongruity x Republican")
    )
  ),
  out = here("tab", "lm_donate.tex")
)

## (3) Potentially others ------------------------------------------------------
