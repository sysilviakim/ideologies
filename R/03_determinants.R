source(here::here("R", "utilities.R"))
source(here::here("R", "rename_lmterm.R"))
# Setup ========================================================================
load(here("data", "tidy", "ces_final.Rda"))
crosswalk <- read_excel(here("data", "raw", "ces_variables_crosswalk.xlsx")) %>%
  clean_names()
names(crosswalk) <- gsub("x", "yr", gsub("_0", "", names(crosswalk)))

# Descriptives =================================================================
## Roughly 16-20% regardless of partisan affiliation ---------------------------
#ces_final %>%
#  map(~ round(prop.table(table(.x$incongruity)), digits = 2))
#
#ces_final %>%
#  map(~ round(prop.table(table(.x$incongruity, .x$pid3)), digits = 2))
#
## Conditional probability statements by partisanship? -------------------------
#temp <- ces_final %>%
#  map(~ pretty_condprob(.x, "incongruity", 1, "pid3", "Democrat"))
#
## Note that these percentages take NA into account!
# Cond. on pid3 == Democrat, Pr(incongruity == 1) is 12.6%
# Cond. on pid3 == Democrat, Pr(incongruity == 1) is 12.9%
# Cond. on pid3 == Democrat, Pr(incongruity == 1) is 9%
# Cond. on pid3 == Democrat, Pr(incongruity == 1) is 7.3%
# Cond. on pid3 == Democrat, Pr(incongruity == 1) is 8.8%

#temp <- ces_final %>%
#  map(~ pretty_condprob(.x, "incongruity", 1, "pid3", "Republican"))

## Note that these percentages take NA into account!
# Cond. on pid3 == Republican, Pr(incongruity == 1) is 14%
# Cond. on pid3 == Republican, Pr(incongruity == 1) is 14.2%
# Cond. on pid3 == Republican, Pr(incongruity == 1) is 19.2%
# Cond. on pid3 == Republican, Pr(incongruity == 1) is 16.9%
# Cond. on pid3 == Republican, Pr(incongruity == 1) is 19.1%

#temp <- ces_final %>%
#  map(~ pretty_condprob(.x, "incongruity", 1, "pid3", "Independent"))
# Cond. on pid3 == Independent, Pr(incongruity == 1) is 12.9%
# Cond. on pid3 == Independent, Pr(incongruity == 1) is 11.2%
# Cond. on pid3 == Independent, Pr(incongruity == 1) is 12.5%
# Cond. on pid3 == Independent, Pr(incongruity == 1) is 10.1%
# Cond. on pid3 == Independent, Pr(incongruity == 1) is 10.9%

## Are they statistically different? -------------------------------------------
## No evidence to reject the null in 2014: p-value = 0.2478
## In all other years, Republicans are more likely to be incongruent via
## a simple t-test (when other variables are accounted for, 2014 also)
#ces_final %>%
#  map(~ .x %>% filter(pid3 != "Independent")) %>%
#  map(~ t.test(.x$incongruity ~ .x$pid3))

# What determines incongruity? =================================================
## Measuring with-in operational incongruence-----------------------------------
# # Scores of each issue sector
bfactor_fscores_full <- fscores(fit, full.scores.SE = TRUE, QMC = TRUE)
issue_scores <- bfactor_fscores_full[, c("S1", "S2", "S3", "S4", "S5")]

# Standard deviation of issue scores
inc_op_sd_vec <- apply(issue_scores, 1, sd, na.rm = TRUE)

# add inc_op_sd to ces_final
bfactor_scores <- as_tibble(bfactor_fscores_full) %>%
  select(-G, -SE_G) 

ces_irt <- bind_cols(
  ces_irt,
  bfactor_scores,
  inc_op_sd = inc_op_sd_vec
) %>%
  select(ID, year, G, SE_G, inc_op_sd)

ces_final <- ces_temp %>%
  imap(
    ~ left_join(.x, ces_irt %>% filter(year == .y), by = "ID") %>%
      select(ID, year, G, SE_G, inc_op_sd, everything())
  )

## Final data including G, SE_G, inc_lca_basic, and inc_op_sd
ces_final <- ces_final %>%
  map(~ .x %>%
        mutate(ID = as.integer(ID))
  )
ces_final <- map2(
  ces_final, ces_lca,
  ~ left_join(.x, .y %>% select(ID, inc_lca_basic), by = "ID")
)

## With-in operational ideology-------------------------------------------------
lm_opr_inc <- ces_final  %>%
  map(
    ~ lm(
      inc_op_sd ~ pid3 +
        pid_strength + newsint + gender + age + race + educ + religion +
        media_tv + media_newspaper + state + income,
      data = .x  ))
lm_opr_inc %>% map(summary)
lm_opr_inc <- lm_opr_inc %>%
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
  lm_opr_inc %>% map("model"),
  column.labels = c("2014", "2016", "2018", "2020", "2022", "2024"),
  dep.var.caption = "Within-operational ideological Incongruity",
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
  out = here("tab", "lm_opr_determinants.tex")
)

## Coefficient plot
font_add(family = "Times New Roman", regular = "times.ttf")
showtext_auto()

coef_plot_data <- imap_dfr(
  lm_opr_inc,
  ~ {
    model <- .x$model
    se <- .x$se_robust
    coefs <- coef(model)
    tibble(
      term = names(coefs),
      estimate = coefs,
      conf.low = coefs - qnorm(0.975) * se,
      conf.high = coefs + qnorm(0.975) * se,
      year = gsub("yr", "", .y)
    ) %>%
      filter(term != "(Intercept)")
  }
)


coef_plot_data$term <- tibble(term = coef_plot_data$term) %>%
  rename_lmterm() %>%
  .$term

key_terms <- c(
  # Partisanship
  "Independent", "Republican",
  "Leaning partisan", "Not very strong partisan", "Strong partisan",
  
  # News interest
  "News interest: some of the time",
  "News interest: only now and then",
  "News interest: hardly at all",
  "News interest: don't know",
  
  # Gender
  "Woman", "Other gender",
  
  # Age
  "Age",
  
  # Race
  "Black", "Hispanic/Latino", "Asian", "Other race",
  
  # Education
  "High school graduate", "Some college", "2-year", "4-year", "Post-grad",
  
  # Religion
  "Catholic", "Jewish", "Other religion",
  
  # Media use
  "Did not watch TV in the past 24 hours",
  "Did not read newspaper in the past 24 hours",
  
  # Income
  "Income: 50k to 100k",
  "Income: 100k to 150k",
  "Income: 150k or more",
  "Income: Prefer not to say"
)


coef_plot_data_filtered <- coef_plot_data %>%
  filter(term %in% key_terms)

coef_plot_data_filtered_clean <- coef_plot_data_filtered %>%
  filter(!is.na(term)) %>%
  mutate(term = factor(term))

p_filtered <- coef_plot_data_filtered_clean %>%
  ggplot(aes(x = estimate, y = factor(term, levels = rev(key_terms)), color = year)) +
  geom_point(position = position_dodge(width = 0.6)) +
  geom_errorbarh(aes(xmin = conf.low, xmax = conf.high), height = 0.2,
                 position = position_dodge(width = 0.6)) +
  labs( title = "Determinants of Within-Operational Ideological Incongruity",
        x = "Coefficient Estimate", y = NULL) +
  theme_minimal(base_size = 11) +
  theme(
    text = element_text(family = "Times New Roman"),
    legend.position = "bottom"
  )

ggsave(here("fig", "coefplot_opr_determinants.pdf"),
       plot = p_filtered,
       width = 7.5, height = 5,
       device = cairo_pdf
)
## ??SE_G?-----------------
lm_opr_inc2 <- ces_final  %>%
  map(
    ~ lm(
      SE_G ~ pid3 +
        pid_strength + newsint + gender + age + race + educ + religion +
        media_tv + media_newspaper + state + income,
      data = .x  ))
lm_opr_inc2 %>% map(summary)
lm_opr_inc2 <- lm_opr_inc2 %>%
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
  lm_opr_inc %>% map("model"),
  column.labels = c("2014", "2016", "2018", "2020", "2022", "2024"),
  dep.var.caption = "Within-operational ideological Incongruity: SE_G",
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
  out = here("tab", "lm_oprSEG_determinants.tex")
)

## Coefficient plot
coef_plot_data <- imap_dfr(
  lm_opr_inc2,
  ~ {
    model <- .x$model
    se <- .x$se_robust
    coefs <- coef(model)
    tibble(
      term = names(coefs),
      estimate = coefs,
      conf.low = coefs - qnorm(0.975) * se,
      conf.high = coefs + qnorm(0.975) * se,
      year = gsub("yr", "", .y)
    ) %>%
      filter(term != "(Intercept)")
  }
)


coef_plot_data$term <- tibble(term = coef_plot_data$term) %>%
  rename_lmterm() %>%
  .$term

key_terms <- c(
  # Partisanship
  "Independent", "Republican",
  "Leaning partisan", "Not very strong partisan", "Strong partisan",
  
  # News interest
  "News interest: some of the time",
  "News interest: only now and then",
  "News interest: hardly at all",
  "News interest: don't know",
  
  # Gender
  "Woman", "Other gender",
  
  # Age
  "Age",
  
  # Race
  "Black", "Hispanic/Latino", "Asian", "Other race",
  
  # Education
  "High school graduate", "Some college", "2-year", "4-year", "Post-grad",
  
  # Religion
  "Catholic", "Jewish", "Other religion",
  
  # Media use
  "Did not watch TV in the past 24 hours",
  "Did not read newspaper in the past 24 hours",
  
  # Income
  "Income: 50k to 100k",
  "Income: 100k to 150k",
  "Income: 150k or more",
  "Income: Prefer not to say"
)

coef_plot_data_filtered <- coef_plot_data %>%
  filter(term %in% key_terms)

coef_plot_data_filtered_clean <- coef_plot_data_filtered %>%
  filter(!is.na(term)) %>%
  mutate(term = factor(term))

p_filtered <- coef_plot_data_filtered_clean %>%
  ggplot(aes(x = estimate, y = factor(term, levels = rev(key_terms)), color = year)) +
  geom_point(position = position_dodge(width = 0.6)) +
  geom_errorbarh(aes(xmin = conf.low, xmax = conf.high), height = 0.2,
                 position = position_dodge(width = 0.6)) +
  labs( title = "Determinants of Within-Operational Ideological Incongruity:SE_G",
        x = "Coefficient Estimate", y = NULL) +
  theme_minimal(base_size = 11) +
  theme(
    text = element_text(family = "Times New Roman"),
    legend.position = "bottom"
  )

ggsave(here("fig", "coefplot_oprSE_G_determinants.pdf"),
       plot = p_filtered,
       width = 7.5, height = 5,
       device = cairo_pdf
)
## Symbolic-Operational---------------------------------------------------------
lm_lca_inc <- ces_final  %>%
  map(
    ~ lm(
      inc_lca_basic ~ pid3 +
        pid_strength + newsint + gender + age + race + educ + religion +
        media_tv + media_newspaper + state + income,
      data = .x ## %>%
      ## 437 entries from 2022
      ## filter(gender != "Other")
    )
  )
lm_lca_inc %>% map(summary)
lm_lca_inc <- lm_lca_inc %>%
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
  lm_lca_inc %>% map("model"),
  column.labels = c("2014", "2016", "2018", "2020", "2022", "2024"),
  dep.var.caption = "ICA Incongruity",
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
  out = here("tab", "lm_lca_determinants.tex")
)

## Coefficient plot
coef_plot_data <- imap_dfr(
  lm_lca_inc,
  ~ {
    model <- .x$model
    se <- .x$se_robust
    coefs <- coef(model)
    tibble(
      term = names(coefs),
      estimate = coefs,
      conf.low = coefs - qnorm(0.975) * se,
      conf.high = coefs + qnorm(0.975) * se,
      year = gsub("yr", "", .y)
    ) %>%
      filter(term != "(Intercept)")
  }
)


coef_plot_data$term <- tibble(term = coef_plot_data$term) %>%
  rename_lmterm() %>%
  .$term

key_terms <- c(
  # Partisanship
  "Independent", "Republican",
  "Leaning partisan", "Not very strong partisan", "Strong partisan",
  
  # News interest
  "News interest: some of the time",
  "News interest: only now and then",
  "News interest: hardly at all",
  "News interest: don't know",
  
  # Gender
  "Woman", "Other gender",
  
  # Age
  "Age",
  
  # Race
  "Black", "Hispanic/Latino", "Asian", "Other race",
  
  # Education
  "High school graduate", "Some college", "2-year", "4-year", "Post-grad",
  
  # Religion
  "Catholic", "Jewish", "Other religion",
  
  # Media use
  "Did not watch TV in the past 24 hours",
  "Did not read newspaper in the past 24 hours",
  
  # Income
  "Income: 50k to 100k",
  "Income: 100k to 150k",
  "Income: 150k or more",
  "Income: Prefer not to say"
)


coef_plot_data_filtered <- coef_plot_data %>%
  filter(term %in% key_terms)

coef_plot_data_filtered_clean <- coef_plot_data_filtered %>%
  filter(!is.na(term)) %>%
  mutate(term = factor(term))

p_filtered <- coef_plot_data_filtered_clean %>%
  ggplot(aes(x = estimate, y = factor(term, levels = rev(key_terms)), color = year)) +
  geom_point(position = position_dodge(width = 0.6)) +
  geom_errorbarh(aes(xmin = conf.low, xmax = conf.high), height = 0.2,
                 position = position_dodge(width = 0.6)) +
  labs( title = "Determinants of Symbolic-Operational Ideological Incongruity",
        x = "Coefficient Estimate", y = NULL) +
  theme_minimal(base_size = 11) +
  theme(
    text = element_text(family = "Times New Roman"),
    legend.position = "bottom"
  )

ggsave(here("fig", "coefplot_lca_determinants.pdf"),
       plot = p_filtered,
       width = 7.5, height = 5,
       device = cairo_pdf
)


# Does incongruity affect participation? =======================================
## (1) Turnout -----------------------------------------------------------------
## Two different incongruities have a different impact: opr(+), sym-opr(-)
### Within_operational ideological incongruity and Turnout----------------------
lm_opr_turnout <- ces_final %>%
  map(
    ~ lm(
      participation_turnout ~ inc_op_sd * pid3 +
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
lm_opr_turnout %>% map(summary)
lm_opr_turnout <- lm_opr_turnout %>%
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
  lm_opr_turnout %>% map("model"),
  column.labels = c("2014", "2016", "2018", "2020", "2022", "2024"),
  dep.var.caption = "Turnout (Incongruity within Operational Ideology)",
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
    c("(Intercept)", "inc_op_sd", "Republican", "Independent"),
    "inc_op_sd x Republican", "inc_op_sd x Independent"
  ),
  out = here("tab", "lm_opr_turnout.tex")
)

## Coefficient plot
coef_plot_data <- imap_dfr(
  lm_opr_turnout,
  ~ {
    model <- .x$model
    se <- .x$se_robust
    coefs <- coef(model)
    tibble(
      term = names(coefs),
      estimate = coefs,
      conf.low = coefs - qnorm(0.975) * se,
      conf.high = coefs + qnorm(0.975) * se,
      year = gsub("yr", "", .y)
    ) %>%
      filter(term != "(Intercept)")
  }
)


coef_plot_data$term <- tibble(term = coef_plot_data$term) %>%
  rename_lmterm() %>%
  .$term

key_terms <- c(
  "Incongruity within Operational Ideology",
  # Partisanship
  "Independent", "Republican",
  "Leaning partisan", "Not very strong partisan", "Strong partisan",
  
  # News interest
  "News interest: some of the time",
  "News interest: only now and then",
  "News interest: hardly at all",
  "News interest: don't know",
  
  # Gender
  "Woman", "Other gender",
  
  # Age
  "Age",
  
  # Race
  "Black", "Hispanic/Latino", "Asian", "Other race",
  
  # Education
  "High school graduate", "Some college", "2-year", "4-year", "Post-grad",
  
  # Religion
  "Catholic", "Jewish", "Other religion",
  
  # Media use
  "Did not watch TV in the past 24 hours",
  "Did not read newspaper in the past 24 hours",
  
  # Income
  "Income: 50k to 100k",
  "Income: 100k to 150k",
  "Income: 150k or more",
  "Income: Prefer not to say"
)

coef_plot_data_filtered <- coef_plot_data %>%
  filter(term %in% key_terms)

coef_plot_data_filtered_clean <- coef_plot_data_filtered %>%
  filter(!is.na(term)) %>%
  mutate(term = factor(term))

p_filtered <- coef_plot_data_filtered_clean %>%
  ggplot(aes(x = estimate, y = factor(term, levels = rev(key_terms)), color = year)) +
  geom_point(position = position_dodge(width = 0.6)) +
  geom_errorbarh(aes(xmin = conf.low, xmax = conf.high), height = 0.2,
                 position = position_dodge(width = 0.6)) +
  labs( title = "Turnout and Incongruity within Operational Ideology",
        x = "Coefficient Estimate", y = NULL) +
  theme_minimal(base_size = 11) +
  theme(
    text = element_text(family = "Times New Roman"),
    legend.position = "bottom"
  )

ggsave(here("fig", "coefplot_opr_turnout.pdf"),
       plot = p_filtered,
       width = 7.5, height = 5,
       device = cairo_pdf
)



### Sym-Opr ideological incongruity and Turnout---------------------------------
lm_lca_turnout <- ces_final %>%
  map(
    ~ lm(
      participation_turnout ~ inc_lca_basic * pid3 +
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
lm_lca_turnout %>% map(summary)
lm_lca_turnout <- lm_lca_turnout %>%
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
  lm_lca_turnout %>% map("model"),
  column.labels = c("2014", "2016", "2018", "2020", "2022", "2024"),
  dep.var.caption = "Turnout (Incongruity between Operational and Symbolic Ideology)",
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
    c("(Intercept)", "Incongruity", "Republican", "Independent"),
    "Incongruity x Republican", "Incongruity x Independent"
  ),
  out = here("tab", "lm_lca_turnout.tex")
)

## Coefficient plot
coef_plot_data <- imap_dfr(
  lm_lca_turnout,
  ~ {
    model <- .x$model
    se <- .x$se_robust
    coefs <- coef(model)
    tibble(
      term = names(coefs),
      estimate = coefs,
      conf.low = coefs - qnorm(0.975) * se,
      conf.high = coefs + qnorm(0.975) * se,
      year = gsub("yr", "", .y)
    ) %>%
      filter(term != "(Intercept)")
  }
)


coef_plot_data$term <- tibble(term = coef_plot_data$term) %>%
  rename_lmterm() %>%
  .$term

key_terms <- c(
  "Incongruity between Operational and Symbolic Ideology",
  # Partisanship
  "Independent", "Republican",
  "Leaning partisan", "Not very strong partisan", "Strong partisan",
  
  # News interest
  "News interest: some of the time",
  "News interest: only now and then",
  "News interest: hardly at all",
  "News interest: don't know",
  
  # Gender
  "Woman", "Other gender",
  
  # Age
  "Age",
  
  # Race
  "Black", "Hispanic/Latino", "Asian", "Other race",
  
  # Education
  "High school graduate", "Some college", "2-year", "4-year", "Post-grad",
  
  # Religion
  "Catholic", "Jewish", "Other religion",
  
  # Media use
  "Did not watch TV in the past 24 hours",
  "Did not read newspaper in the past 24 hours",
  
  # Income
  "Income: 50k to 100k",
  "Income: 100k to 150k",
  "Income: 150k or more",
  "Income: Prefer not to say"
)

coef_plot_data_filtered <- coef_plot_data %>%
  filter(term %in% key_terms)

coef_plot_data_filtered_clean <- coef_plot_data_filtered %>%
  filter(!is.na(term)) %>%
  mutate(term = factor(term))

p_filtered <- coef_plot_data_filtered_clean %>%
  ggplot(aes(x = estimate, y = factor(term, levels = rev(key_terms)), color = year)) +
  geom_point(position = position_dodge(width = 0.6)) +
  geom_errorbarh(aes(xmin = conf.low, xmax = conf.high), height = 0.2,
                 position = position_dodge(width = 0.6)) +
  labs( title = "Turnout and Incongruity between Operational and Symbolic Ideology",
        x = "Coefficient Estimate", y = NULL) +
  theme_minimal(base_size = 11) +
  theme(
    text = element_text(family = "Times New Roman"),
    legend.position = "bottom",
    plot.title.position = "plot",
    plot.title = element_text(hjust = 0.5),  # 가운데 정렬
    plot.margin = margin(t = 20, r = 10, b = 10, l = 10)
  )

ggsave(here("fig", "coefplot_lca_turnout.pdf"),
       plot = p_filtered,
       width = 7.5, height = 5,
       device = cairo_pdf
)


## (2) Donation ----------------------------------------------------------------
## Mixed results
### Within_operational ideological incongruity and Donation---------------------
lm_opr_donate <- ces_final %>%
  map(
    ~ lm(
      participation_donate ~ inc_op_sd * pid3 +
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
lm_opr_donate %>% map(summary)
lm_opr_donate <- lm_opr_donate %>%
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
  lm_opr_donate %>% map("model"),
  column.labels = c("2014", "2016", "2018", "2020", "2022", "2024"),
  dep.var.caption = "Donation (Incongruity within Operational Ideology)",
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
    c("(Intercept)", "inc_op_sd", "Republican", "Independent"),
    "inc_op_sd x Republican", "inc_op_sd x Independent"
  ),
  out = here("tab", "lm_opr_donation.tex")
)

## Coefficient plot
coef_plot_data <- imap_dfr(
  lm_opr_donate,
  ~ {
    model <- .x$model
    se <- .x$se_robust
    coefs <- coef(model)
    tibble(
      term = names(coefs),
      estimate = coefs,
      conf.low = coefs - qnorm(0.975) * se,
      conf.high = coefs + qnorm(0.975) * se,
      year = gsub("yr", "", .y)
    ) %>%
      filter(term != "(Intercept)")
  }
)


coef_plot_data$term <- tibble(term = coef_plot_data$term) %>%
  rename_lmterm() %>%
  .$term

key_terms <- c(
  "Incongruity within Operational Ideology",
  # Partisanship
  "Independent", "Republican",
  "Leaning partisan", "Not very strong partisan", "Strong partisan",
  
  # News interest
  "News interest: some of the time",
  "News interest: only now and then",
  "News interest: hardly at all",
  "News interest: don't know",
  
  # Gender
  "Woman", "Other gender",
  
  # Age
  "Age",
  
  # Race
  "Black", "Hispanic/Latino", "Asian", "Other race",
  
  # Education
  "High school graduate", "Some college", "2-year", "4-year", "Post-grad",
  
  # Religion
  "Catholic", "Jewish", "Other religion",
  
  # Media use
  "Did not watch TV in the past 24 hours",
  "Did not read newspaper in the past 24 hours",
  
  # Income
  "Income: 50k to 100k",
  "Income: 100k to 150k",
  "Income: 150k or more",
  "Income: Prefer not to say"
)

coef_plot_data_filtered <- coef_plot_data %>%
  filter(term %in% key_terms)

coef_plot_data_filtered_clean <- coef_plot_data_filtered %>%
  filter(!is.na(term)) %>%
  mutate(term = factor(term))

p_filtered <- coef_plot_data_filtered_clean %>%
  ggplot(aes(x = estimate, y = factor(term, levels = rev(key_terms)), color = year)) +
  geom_point(position = position_dodge(width = 0.6)) +
  geom_errorbarh(aes(xmin = conf.low, xmax = conf.high), height = 0.2,
                 position = position_dodge(width = 0.6)) +
  labs( title = "Donation and Incongruity within Operational Ideology",
        x = "Coefficient Estimate", y = NULL) +
  theme_minimal(base_size = 11) +
  theme(
    text = element_text(family = "Times New Roman"),
    legend.position = "bottom"
  )

ggsave(here("fig", "coefplot_opr_donation.pdf"),
       plot = p_filtered,
       width = 7.5, height = 5,
       device = cairo_pdf
)


### Sym-Opr ideological incongruity and Donation--------------------------------
lm_lca_donate <- ces_final %>%
  map(
    ~ lm(
      participation_donate ~ inc_lca_basic * pid3 +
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
lm_lca_donate %>% map(summary)
lm_lca_donate <- lm_lca_donate %>%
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
  lm_lca_turnout %>% map("model"),
  column.labels = c("2014", "2016", "2018", "2020", "2022", "2024"),
  dep.var.caption = "Donation (Incongruity between Operational and Symbolic Ideology)",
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
    c("(Intercept)", "Incongruity", "Republican", "Independent"),
    "Incongruity x Republican", "Incongruity x Independent"
  ),
  out = here("tab", "lm_lca_turnout.tex")
)

## Coefficient plot
coef_plot_data <- imap_dfr(
  lm_lca_donate,
  ~ {
    model <- .x$model
    se <- .x$se_robust
    coefs <- coef(model)
    tibble(
      term = names(coefs),
      estimate = coefs,
      conf.low = coefs - qnorm(0.975) * se,
      conf.high = coefs + qnorm(0.975) * se,
      year = gsub("yr", "", .y)
    ) %>%
      filter(term != "(Intercept)")
  }
)


coef_plot_data$term <- tibble(term = coef_plot_data$term) %>%
  rename_lmterm() %>%
  .$term

key_terms <- c(
  "Incongruity between Operational and Symbolic Ideology",
  # Partisanship
  "Independent", "Republican",
  "Leaning partisan", "Not very strong partisan", "Strong partisan",
  
  # News interest
  "News interest: some of the time",
  "News interest: only now and then",
  "News interest: hardly at all",
  "News interest: don't know",
  
  # Gender
  "Woman", "Other gender",
  
  # Age
  "Age",
  
  # Race
  "Black", "Hispanic/Latino", "Asian", "Other race",
  
  # Education
  "High school graduate", "Some college", "2-year", "4-year", "Post-grad",
  
  # Religion
  "Catholic", "Jewish", "Other religion",
  
  # Media use
  "Did not watch TV in the past 24 hours",
  "Did not read newspaper in the past 24 hours",
  
  # Income
  "Income: 50k to 100k",
  "Income: 100k to 150k",
  "Income: 150k or more",
  "Income: Prefer not to say"
)

coef_plot_data_filtered <- coef_plot_data %>%
  filter(term %in% key_terms)

coef_plot_data_filtered_clean <- coef_plot_data_filtered %>%
  filter(!is.na(term)) %>%
  mutate(term = factor(term))

p_filtered <- coef_plot_data_filtered_clean %>%
  ggplot(aes(x = estimate, y = factor(term, levels = rev(key_terms)), color = year)) +
  geom_point(position = position_dodge(width = 0.6)) +
  geom_errorbarh(aes(xmin = conf.low, xmax = conf.high), height = 0.2,
                 position = position_dodge(width = 0.6)) +
  labs( title = "Donation and Incongruity between Operational and Symbolic Ideology",
        x = "Coefficient Estimate", y = NULL) +
  theme_minimal(base_size = 11) +
  theme(
    text = element_text(family = "Times New Roman"),
    legend.position = "bottom",
    plot.title.position = "plot",
    plot.title = element_text(hjust = 0.5),  # 가운데 정렬
    plot.margin = margin(t = 20, r = 10, b = 10, l = 10)
  )

ggsave(here("fig", "coefplot_lca_donation.pdf"),
       plot = p_filtered,
       width = 7.5, height = 5,
       device = cairo_pdf
)

## (3) Vote Choice -------------------------------------------------------------
## Using presidential election response


### Within_operational ideological incongruity and Vote Choice------------------
### Sym-Opr ideological incongruity and Vote Choice-----------------------------
