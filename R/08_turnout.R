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
# Does Incongruence affect participation? 
# (1) Turnout ================================================================
### Should add two types of Incongruence in one model
## lz ver. --------------------------------------------------------------------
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

## lzstar ver. ----------------------------------------------------------------
### Tunrout: Without interaction term ------------------------------------------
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
  out = here("tab", "lm_turnout_star.tex")
)

## Turnout Coefficient plot (without interaction) - full ver.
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

## Turnout Coefficient plot(without interaction) - succinct ver.
coef_plot_data_filtered <- coef_plot_data %>%
  filter(term %in% sum_terms)

coef_plot_data_filtered_clean <- coef_plot_data_filtered %>%
  filter(!is.na(term)) %>%
  mutate(term = factor(term))

p_filtered <- coef_plot_data_filtered_clean %>%
  ggplot(
    aes(
      x = estimate, y = factor(term, levels = rev(sum_terms)), 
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
  here("fig", "coefplot_turnout_star_sum.pdf"),
  plot = p_filtered,
  width = 7.5, height = 3,
  device = cairo_pdf
)

### Turnout: With interaction term --------------------------------------------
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
# (2) Donation ================================================================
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