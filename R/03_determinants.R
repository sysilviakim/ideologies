source(here::here("R", "utilities.R"))

# Setup ========================================================================
load(here("data", "tidy", "ces_final.Rda"))
crosswalk <- read_excel(here("data", "raw", "ces_variables_crosswalk.xlsx")) %>%
  clean_names()
names(crosswalk) <- gsub("x", "yr", gsub("_0", "", names(crosswalk)))

## Quickly create pid_strength_full and relevel existing pid_strength
ces_final <- ces_final %>%
  map(
    ~ .x %>%
      mutate(
        pid3 = fct_relevel(
          ## Democrat as baseline again
          pid3, "Democrat", "Independent", "Republican"
        ),
        pid_strength_full = pid_strength,
        ## Put independents and leaners in a single category
        pid_strength = fct_collapse(
          pid_strength,
          "Independents/Leaners" = c("Independent", "Lean")
        ),
      )
  )

# Descriptives =================================================================
## Within-operational ideology
ces_final %>%
  map_dbl(~ round(prop.table(table(.x$inc_lzstar))[[2]] * 100, digits = 1))

## Symbolic-operational ideology
ces_final %>%
  map_dbl(~ round(prop.table(table(.x$inc_lca_basic))[[2]] * 100, digits = 1))

## table
within <- ces_final %>%
  map_dbl(~ round(prop.table(table(.x$inc_lzstar))[[2]] * 100, 1))
symop <- ces_final %>%
  map_dbl(~ round(prop.table(table(.x$inc_lca_basic))[[2]] * 100, 1))

col_lab <- sub("^yr", "", names(within))
tab <- rbind(
  "Within-operational incongruence" = within,
  "Symbolic-operational incongruence" = symop
)
colnames(tab) <- col_lab
stargazer(
  tab,
  summary = FALSE,
  rownames = TRUE,
  digits = 1,
  float = FALSE,
  no.space = TRUE,
  header = FALSE,
  out = here("tab", "inc_ratios.tex")
)

## Conditional probability statements by partisanship? -------------------------
## Within-operational ideology by pid3
ces_final %>%
  map(~ round(prop.table(table(.x$inc_lzstar, .x$pid3)) * 100, digits = 2))

## Conditional prob by pid3
temp <- ces_final %>%
  map(
    ~ pretty_condprob(
      .x, "inc_lzstar", 1, "pid3", "Democrat",
      na_policy = "drop_any"
    )
  )

temp <- ces_final %>%
  map(
    ~ pretty_condprob(
      .x, "inc_lzstar", 1, "pid3", "Independent",
      na_policy = "drop_any"
    )
  )

temp <- ces_final %>%
  map(
    ~ pretty_condprob(
      .x, "inc_lzstar", 1, "pid3", "Republican",
      na_policy = "drop_any"
    )
  )

## Symbolic-operational ideology
ces_final %>%
  map(~ round(prop.table(table(.x$inc_lca_basic, .x$pid3)) * 100, digits = 2))

## Conditional prob by pid3
temp <- ces_final %>%
  map(
    ~ pretty_condprob(
      .x, "inc_lca_basic", 1, "pid3", "Democrat",
      na_policy = "drop_any"
    )
  )

temp <- ces_final %>%
  map(
    ~ pretty_condprob(
      .x, "inc_lca_basic", 1, "pid3", "Independent",
      na_policy = "drop_any"
    )
  )

temp <- ces_final %>%
  map(
    ~ pretty_condprob(
      .x, "inc_lca_basic", 1, "pid3", "Republican",
      na_policy = "drop_any"
    )
  )

## Tables
pid_order <- c("Democrat", "Independent", "Republican")

### Within-opr inc share by pid3
within_mat <- sapply(
  ces_final,
  function(d) {
    tb <- round(prop.table(table(d$inc_lzstar, d$pid3)) * 100, digits = 2)
    tb["1", pid_order]
  }
)

rownames(within_mat) <- pid_order
colnames(within_mat) <- sub("^yr", "", names(ces_final))

stargazer(
  round(within_mat, 2),
  summary = FALSE, rownames = TRUE, digits = 2,
  float = FALSE, no.space = TRUE, header = FALSE,
  out = here("tab", "sum_lzstar_pid3.tex")
)

### Sym-opr inc share by pid3
symop_mat <- sapply(
  ces_final,
  function(d) {
    tb <- round(prop.table(table(d$inc_lca_basic, d$pid3)) * 100, digits = 2)
    tb["1", pid_order]
  }
)
rownames(symop_mat) <- pid_order
colnames(symop_mat) <- sub("^yr", "", names(ces_final))

stargazer(
  round(symop_mat, 2),
  summary = FALSE, rownames = TRUE, digits = 2,
  float = FALSE, no.space = TRUE, header = FALSE,
  out = here("tab", "sum_lca_pid3.tex")
)

### Within-operational
within_mat <- sapply(
  ces_final,
  function(d) {
    pt <- prop.table(table(d$inc_lzstar, d$pid3), margin = 2) * 100
    pt["1", pid_order]
  }
)

### Symbolic-operational
symop_mat <- sapply(
  ces_final,
  function(d) {
    pt <- prop.table(table(d$inc_lca_basic, d$pid3), margin = 2) * 100
    pt["1", pid_order]
  }
)

dir.create(here("tab"), recursive = TRUE, showWarnings = FALSE)

stargazer(
  round(within_mat, 1),
  summary = FALSE, rownames = TRUE, digits = 1, float = FALSE, no.space = TRUE, header = FALSE,
  out = here("tab", "cond_lzstar_pid3.tex")
)

stargazer(
  round(symop_mat, 1),
  summary = FALSE, rownames = TRUE, digits = 1, float = FALSE, no.space = TRUE, header = FALSE,
  out = here("tab", "cond_lca_pid3.tex")
)


## Note that if we keep NA values, the numbers are vastly different
## Symbolic independents + missing values in policies (we did not impute)
temp <- ces_final %>%
  map(~ pretty_condprob(.x, "inc_lca_basic", 1, "pid3", "Democrat"))

temp <- ces_final %>%
  map(~ pretty_condprob(.x, "inc_lca_basic", 1, "pid3", "Independent"))

temp <- ces_final %>%
  map(~ pretty_condprob(.x, "inc_lca_basic", 1, "pid3", "Republican"))


## Are they statistically different? -------------------------------------------
## No evidence to reject the null in 2014: p-value = 0.2478
## In all other years, Republicans are more likely to be incongruent via
## a simple t-test (when other variables are accounted for, 2014 also)
# ces_final %>%
#  map(~ .x %>% filter(pid3 != "Independent")) %>%
#  map(~ t.test(.x$Incongruence ~ .x$pid3))

# What determines Incongruence? =================================================
## Within-operational ideology--------------------------------------------------

### lz ver. --------------------------------------------------------------------
lm_opr_inc <- ces_final %>%
  map(
    ~ lm(
      inc_lz ~ pid3 +
        pid_strength + newsint + gender + age + race + educ + religion +
        media_tv + media_newspaper + state + income,
      data = .x
    )
  )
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
  dep.var.caption = "Within-Operational Incongruence",
  ## skip dep.var.labels
  dep.var.labels.include = FALSE,
  omit = c("^state", "Constant"),
  digits = 3,
  float = FALSE,
  ## res. std. error and f-stat omit
  omit.stat = c("ser", "f"),
  model.numbers = FALSE,
  star.cutoffs = c(0.05, 0.01, 0.001),
  header = FALSE,
  no.space = TRUE,
  order = order_vec,
  out = here("tab", "lm_opr_determinants.tex")
)

## Coefficient plot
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

coef_plot_data_filtered <- coef_plot_data %>%
  filter(term %in% key_terms)

coef_plot_data_filtered_clean <- coef_plot_data_filtered %>%
  filter(!is.na(term)) %>%
  mutate(term = factor(term))

p_filtered <- coef_plot_data_filtered_clean %>%
  ggplot(aes(x = estimate, y = factor(term, levels = rev(key_terms)), color = year)) +
  geom_point(position = position_dodge(width = 0.6)) +
  geom_errorbarh(aes(xmin = conf.low, xmax = conf.high),
    height = 0.2,
    position = position_dodge(width = 0.6)
  ) +
  labs(x = "Coefficient Estimate", y = NULL) +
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

### lzstar ver ----------------------------------------------------------------
lm_opr_inc_star <- ces_final %>%
  map(
    ~ lm(
      inc_lzstar ~ pid3 +
        pid_strength + newsint + gender + age + race + educ + religion +
        media_tv + media_newspaper + state + income,
      data = .x
    )
  )
lm_opr_inc_star %>% map(summary)
lm_opr_inc_star <- lm_opr_inc_star %>%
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
  lm_opr_inc_star %>% map("model"),
  column.labels = c("2014", "2016", "2018", "2020", "2022", "2024"),
  dep.var.caption = "Within-Operational Incongruence(lz_star)",
  ## skip dep.var.labels
  dep.var.labels.include = FALSE,
  omit = c("^state", "Constant"),
  digits = 3,
  float = FALSE,
  ## res. std. error and f-stat omit
  omit.stat = c("ser", "f"),
  model.numbers = FALSE,
  star.cutoffs = c(0.05, 0.01, 0.001),
  header = FALSE,
  order = order_vec,
  no.space = TRUE,
  out = here("tab", "lm_opr_determinants_star.tex")
)

## Coefficient plot
font_add(family = "Times New Roman", regular = "Times New Roman.ttf")
showtext_auto()

coef_plot_data <- imap_dfr(
  lm_opr_inc_star,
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

coef_plot_data_filtered <- coef_plot_data %>%
  filter(term %in% key_terms)

coef_plot_data_filtered_clean <- coef_plot_data_filtered %>%
  filter(!is.na(term)) %>%
  mutate(term = factor(term))

p_filtered <- coef_plot_data_filtered_clean %>%
  ggplot(
    aes(
      x = estimate, y = factor(term, levels = rev(key_terms)), 
      color = year, shape = year
    )
  ) + 
  scale_color_viridis_d(direction = -1, end = 0.85) + 
  geom_point(position = position_dodge(width = 0.6)) +
  geom_errorbarh(aes(xmin = conf.low, xmax = conf.high),
    height = 0.2,
    position = position_dodge(width = 0.6)
  ) +
  labs(x = "Coefficient Estimate", y = NULL) +
  theme_minimal(base_size = 11) +
  theme(
    text = element_text(family = "Times New Roman"),
    legend.position = "bottom"
  ) + 
  guides(color = guide_legend(nrow = 1))

ggsave(here("fig", "coefplot_opr_determinants_star.pdf"),
  plot = p_filtered,
  width = 7.5, height = 6,
  device = cairo_pdf
)

## Symbolic-Operational---------------------------------------------------------
lm_lca_inc <- ces_final %>%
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
  dep.var.caption = "Symbolic-Operational Incongruence",
  ## skip dep.var.labels
  dep.var.labels.include = FALSE,
  omit = c("^state", "Constant"),
  digits = 3,
  float = FALSE,
  ## res. std. error and f-stat omit
  omit.stat = c("ser", "f"),
  model.numbers = FALSE,
  star.cutoffs = c(0.05, 0.01, 0.001),
  header = FALSE,
  order = order_vec,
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

coef_plot_data_filtered <- coef_plot_data %>%
  filter(term %in% key_terms)

coef_plot_data_filtered_clean <- coef_plot_data_filtered %>%
  filter(!is.na(term)) %>%
  mutate(term = factor(term))

p_filtered <- coef_plot_data_filtered_clean %>%
  ggplot(
    aes(
      x = estimate, y = factor(term, levels = rev(key_terms)), 
      color = year, shape = year
    )
  ) + 
  scale_color_viridis_d(direction = -1, end = 0.85) +
  geom_point(position = position_dodge(width = 0.6)) +
  geom_errorbarh(aes(xmin = conf.low, xmax = conf.high),
    height = 0.2,
    position = position_dodge(width = 0.6)
  ) +
  labs(x = "Coefficient Estimate", y = NULL) +
  theme_minimal(base_size = 11) +
  theme(
    text = element_text(family = "Times New Roman"),
    legend.position = "bottom"
  ) + 
  guides(color = guide_legend(nrow = 1))

ggsave(here("fig", "coefplot_lca_determinants.pdf"),
  plot = p_filtered,
  width = 7.5, height = 6,
  device = cairo_pdf
)

# Does Incongruence affect participation? =======================================
## (1) Turnout -----------------------------------------------------------------
### Should add two types of Incongruence in one model
### lz ver. --------------------------------------------------------------------
lm_turnout <- ces_final %>%
  map(
    ~ lm(
      participation_turnout ~ inc_lz * pid3 + inc_lca_basic * pid3 +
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

base_terms <- tibble(term = names(lm_turnout[[1]]$model$coefficients)) %>%
  rename_lmterm() %>%
  .$term


stargazer(
  lm_turnout %>% map("model"),
  se = lm_turnout %>% map("se_robust"),
  column.labels = c("2014", "2016", "2018", "2020", "2022", "2024"),
  dep.var.caption = "General Election Turnout",
  dep.var.labels.include = FALSE,
  omit.stat = c("ser", "f"),
  digits = 3,
  float = FALSE,
  model.numbers = FALSE,
  star.cutoffs = c(0.05, 0.01, 0.001),
  header = FALSE,
  no.space = TRUE,
  omit = c("^state", "Constant"),
  order = order_vec,
  out = here("tab", "lm_turnout_lz.tex")
)


## Coefficient plot
coef_plot_data <- imap_dfr(
  lm_turnout,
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

coef_plot_data_filtered <- coef_plot_data %>%
  filter(term %in% key_terms)

coef_plot_data_filtered_clean <- coef_plot_data_filtered %>%
  filter(!is.na(term)) %>%
  mutate(term = factor(term))

p_filtered <- coef_plot_data_filtered_clean %>%
  ggplot(aes(x = estimate, y = factor(term, levels = rev(key_terms)), color = year)) +
  geom_point(position = position_dodge(width = 0.6)) +
  geom_errorbarh(aes(xmin = conf.low, xmax = conf.high),
    height = 0.2,
    position = position_dodge(width = 0.6)
  ) +
  labs(x = "Coefficient Estimate", y = NULL) +
  theme_minimal(base_size = 11) +
  theme(
    text = element_text(family = "Times New Roman"),
    legend.position = "bottom"
  )

ggsave(here("fig", "coefplot_turnout_lz.pdf"),
  plot = p_filtered,
  width = 7.5, height = 5,
  device = cairo_pdf
)

### lzstar ver. ----------------------------------------------------------------
# Without interaction term
lm_turnout_star <- ces_final %>%
  map(
    ~ lm(
      participation_turnout ~ inc_lzstar + inc_lca_basic + pid3 +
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

lm_turnout_star <- lm_turnout_star %>%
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

base_terms <- tibble(term = names(lm_turnout_star[[1]]$model$coefficients)) %>%
  rename_lmterm() %>%
  .$term

stargazer(
  lm_turnout_star %>% map("model"),
  se = lm_turnout_star %>% map("se_robust"),
  column.labels = c("2014", "2016", "2018", "2020", "2022", "2024"),
  dep.var.caption = "General Election Turnout(lzstar)",
  dep.var.labels.include = FALSE,
  omit.stat = c("ser", "f"),
  digits = 3,
  float = FALSE,
  model.numbers = FALSE,
  star.cutoffs = c(0.05, 0.01, 0.001),
  header = FALSE,
  no.space = TRUE,
  omit = c("^state", "Constant"),
  order = order_vec,
  out = here("tab", "lm_turnout_star.tex")
)

## Coefficient plot
coef_plot_data <- imap_dfr(
  lm_turnout_star,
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

coef_plot_data_filtered <- coef_plot_data %>%
  filter(term %in% key_terms)

coef_plot_data_filtered_clean <- coef_plot_data_filtered %>%
  filter(!is.na(term)) %>%
  mutate(term = factor(term))

p_filtered <- coef_plot_data_filtered_clean %>%
  ggplot(
    aes(
      x = estimate, y = factor(term, levels = rev(key_terms)), 
      color = year, shape = year
    )
  ) + 
  scale_color_viridis_d(direction = -1, end = 0.85) +
  geom_point(position = position_dodge(width = 0.6)) +
  geom_errorbarh(aes(xmin = conf.low, xmax = conf.high),
    height = 0.2,
    position = position_dodge(width = 0.6)
  ) +
  labs(x = "Coefficient Estimate", y = NULL) +
  theme_minimal(base_size = 11) +
  theme(
    text = element_text(family = "Times New Roman"),
    legend.position = "bottom"
  ) + 
  guides(color = guide_legend(nrow = 1))

ggsave(
  here("fig", "coefplot_turnout_star.pdf"),
  plot = p_filtered,
  width = 7.5, height = 6,
  device = cairo_pdf
)

# With interaction term
lm_turnout_star <- ces_final %>%
  map(
    ~ lm(
      participation_turnout ~ inc_lzstar * pid3 + inc_lca_basic * pid3 +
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

lm_turnout_star <- lm_turnout_star %>%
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

base_terms <- tibble(term = names(lm_turnout_star[[1]]$model$coefficients)) %>%
  rename_lmterm() %>%
  .$term

stargazer(
  lm_turnout_star %>% map("model"),
  se = lm_turnout_star %>% map("se_robust"),
  column.labels = c("2014", "2016", "2018", "2020", "2022", "2024"),
  dep.var.caption = "General Election Turnout",
  dep.var.labels.include = FALSE,
  omit.stat = c("ser", "f"),
  digits = 3,
  float = FALSE,
  model.numbers = FALSE,
  star.cutoffs = c(0.05, 0.01, 0.001),
  header = FALSE,
  no.space = TRUE,
  omit = c("^state", "Constant"),
  order = order_vec,
  out = here("tab", "lm_turnout_intr_star.tex")
)

## Coefficient plot
coef_plot_data <- imap_dfr(
  lm_turnout_star,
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

coef_plot_data_filtered <- coef_plot_data %>%
  filter(term %in% key_terms)

coef_plot_data_filtered_clean <- coef_plot_data_filtered %>%
  filter(!is.na(term)) %>%
  mutate(term = factor(term))

p_filtered <- coef_plot_data_filtered_clean %>%
  ggplot(
    aes(
      x = estimate, y = factor(term, levels = rev(key_terms)), 
      color = year, shape = year
    )
  ) + 
  scale_color_viridis_d(direction = -1, end = 0.85) +
  geom_point(position = position_dodge(width = 0.6)) +
  geom_errorbarh(aes(xmin = conf.low, xmax = conf.high),
                 height = 0.2,
                 position = position_dodge(width = 0.6)
  ) +
  labs(x = "Coefficient Estimate", y = NULL) +
  theme_minimal(base_size = 11) +
  theme(
    text = element_text(family = "Times New Roman"),
    legend.position = "bottom"
  ) + 
  guides(color = guide_legend(nrow = 1))

ggsave(
  here("fig", "coefplot_turnout_intr_star.pdf"),
  plot = p_filtered,
  width = 7.5, height = 6,
  device = cairo_pdf
)
## (2) Donation ----------------------------------------------------------------
## Mixed results
### lz ver. --------------------------------------------------------------------
lm_donate <- ces_final %>%
  map(
    ~ lm(
      participation_donate ~ inc_lz * pid3 + inc_lca_basic * pid3 +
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
  se = lm_donate %>% map("se_robust"),
  column.labels = c("2014", "2016", "2018", "2020", "2022", "2024"),
  dep.var.caption = "Donation",
  dep.var.labels.include = FALSE,
  omit = c("^state", "Constant"),
  digits = 3,
  float = FALSE,
  omit.stat = c("ser", "f"),
  model.numbers = FALSE,
  star.cutoffs = c(0.05, 0.01, 0.001),
  header = FALSE,
  no.space = TRUE,
  order = order_vec,
  out = here("tab", "lm_donation_lz.tex")
)

## Coefficient plot
coef_plot_data <- imap_dfr(
  lm_donate,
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

coef_plot_data_filtered <- coef_plot_data %>%
  filter(term %in% key_terms)

coef_plot_data_filtered_clean <- coef_plot_data_filtered %>%
  filter(!is.na(term)) %>%
  mutate(term = factor(term))

p_filtered <- coef_plot_data_filtered_clean %>%
  ggplot(aes(x = estimate, y = factor(term, levels = rev(key_terms)), color = year)) +
  geom_point(position = position_dodge(width = 0.6)) +
  geom_errorbarh(aes(xmin = conf.low, xmax = conf.high),
    height = 0.2,
    position = position_dodge(width = 0.6)
  ) +
  labs(x = "Coefficient Estimate", y = NULL) +
  theme_minimal(base_size = 11) +
  theme(
    text = element_text(family = "Times New Roman"),
    legend.position = "bottom"
  )

ggsave(here("fig", "coefplot_donation_lz.pdf"),
  plot = p_filtered,
  width = 7.5, height = 5,
  device = cairo_pdf
)


### lzstar ver. ----------------------------------------------------------------
lm_donate_star <- ces_final %>%
  map(
    ~ lm(
      participation_donate ~ inc_lzstar * pid3 + inc_lca_basic * pid3 +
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
lm_donate_star %>% map(summary)
lm_donate_star <- lm_donate_star %>%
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
  lm_donate_star %>% map("model"),
  se = lm_donate_star %>% map("se_robust"),
  column.labels = c("2014", "2016", "2018", "2020", "2022", "2024"),
  dep.var.caption = "Donation(lzstar)",
  dep.var.labels.include = FALSE,
  omit = c("^state", "Constant"),
  digits = 3,
  float = FALSE,
  omit.stat = c("ser", "f"),
  model.numbers = FALSE,
  star.cutoffs = c(0.05, 0.01, 0.001),
  header = FALSE,
  no.space = TRUE,
  order = order_vec,
  out = here("tab", "lm_donation_star.tex")
)

## Coefficient plot
coef_plot_data <- imap_dfr(
  lm_donate_star,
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

coef_plot_data_filtered <- coef_plot_data %>%
  filter(term %in% key_terms)

coef_plot_data_filtered_clean <- coef_plot_data_filtered %>%
  filter(!is.na(term)) %>%
  mutate(term = factor(term))

p_filtered <- coef_plot_data_filtered_clean %>%
  ggplot(aes(x = estimate, y = factor(term, levels = rev(key_terms)), color = year)) +
  geom_point(position = position_dodge(width = 0.6)) +
  geom_errorbarh(aes(xmin = conf.low, xmax = conf.high),
    height = 0.2,
    position = position_dodge(width = 0.6)
  ) +
  labs(x = "Coefficient Estimate", y = NULL) +
  theme_minimal(base_size = 11) +
  theme(
    text = element_text(family = "Times New Roman"),
    legend.position = "bottom",
    plot.title.position = "plot",
    plot.title = element_text(hjust = 0.5),
    plot.margin = margin(t = 20, r = 10, b = 10, l = 10)
  )

ggsave(here("fig", "coefplot_donation_star.pdf"),
  plot = p_filtered,
  width = 7.5, height = 5,
  device = cairo_pdf
)