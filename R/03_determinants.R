source(here::here("R", "utilities.R"))

# Setup ========================================================================
load(here("data", "tidy", "ces_final.Rda"))
load(here("data", "tidy", "crosswalk.Rda"))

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
stargazer_summary(tab, "inc_ratios.tex", digits = 1)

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

stargazer_summary(round(within_mat, 2), "sum_lzstar_pid3.tex", digits = 2)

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

stargazer_summary(round(symop_mat, 2), "sum_lca_pid3.tex", digits = 2)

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

stargazer_summary(round(within_mat, 1), "cond_lzstar_pid3.tex", digits = 1)

stargazer_summary(round(symop_mat, 1), "cond_lca_pid3.tex", digits = 1)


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

# What determines incongruence? ================================================
## Within-operational ideology--------------------------------------------------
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
lm_opr_inc_star <- postprocess_models(lm_opr_inc_star)

stargazer_regression(
  lm_opr_inc_star,
  dep_var_caption = "Within-operational Incongruence",
  outfile = "lm_opr_determinants_star.tex",
  include_se = FALSE
)

## W-opr coefficient plot (using extract_model_coefs utility)
# Use if to load font regardless of system platform (MacOS vs. Windows)
if (Sys.info()[["sysname"]] == "Darwin") {
  # MacOS
  font_add(
    family = "Times New Roman",
    regular = "/System/Library/Fonts/Supplemental/Times New Roman.ttf"
  )
} else if (Sys.info()[["sysname"]] == "Windows") {
  # Windows
  font_add(
    family = "Times New Roman",
    regular = "C:/Windows/Fonts/times.ttf"
  )
}
showtext_auto()

# Extract all coefficients for succinct coefficient plot
coef_plot_data_all <- extract_model_coefs(
  lm_opr_inc_star,
  rename_terms = TRUE,
  filter_terms = NULL
)

## W-opr coefficient plot - succinct ver.
sum_terms <- c(
  "Independent",
  "Republican",
  "Strong partisan",
  "Not very strong partisan"
)
coef_plot_data_sum <- coef_plot_data_all %>%
  filter(term %in% sum_terms) %>%
  mutate(term = factor(term, levels = rev(sum_terms)))

p_filtered <- coef_plot_data_sum %>%
  ggplot(aes(x = estimate, y = term, color = year, shape = year)) +
  scale_color_viridis_d(direction = -1, end = 0.85) +
  geom_vline(xintercept = 0, linetype = "dotted", color = "black", linewidth = 1) +
  geom_point(position = position_dodge(width = 0.6)) +
  geom_errorbar(aes(xmin = conf.low, xmax = conf.high),
    height = 0.2,
    position = position_dodge(width = 0.6),
    orientation = "y"
  ) +
  scale_x_continuous(labels = function(x) formatC(x, digits = 3, format = "f")) +
  labs(x = "Coefficient Estimate", y = NULL, color = "Year", shape = "Year") +
  theme_minimal(base_size = 18) +
  theme(
    text = element_text(family = "Times New Roman"),
    legend.position = "bottom",
    panel.grid.major = element_line(linetype = "dotted"),
    panel.grid.minor = element_line(linetype = "dotted"),
    # Legend text is held below base_size so six year entries still fit on
    # one row at the enlarged base font.
    legend.title = element_text(size = 15),
    legend.text = element_text(size = 13),
    # Pull the legend up toward the panel; the defaults scale with base_size
    # and leave a wide band of white space at base_size 18.
    legend.box.spacing = unit(0.15, "cm"),
    legend.margin = margin(t = 0, r = 0, b = 0, l = 0),
    plot.margin = margin(t = 5.5, r = 8, b = 2, l = 5.5)
  ) +
  guides(color = guide_legend(nrow = 1))

ggsave(
  here("fig", "coefplot_opr_det_star_sum.pdf"),
  plot = p_filtered,
  width = 7.5, height = 3.9,
  device = cairo_pdf
)

## Symbolic-operational---------------------------------------------------------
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
lm_lca_inc <- postprocess_models(lm_lca_inc)

stargazer_regression(
  lm_lca_inc,
  dep_var_caption = "Symbolic-operational Incongruence",
  outfile = "lm_lca_determinants.tex",
  include_se = FALSE
)

## Sym-opr coefficient plot - succinct ver.
coef_plot_data_lca_all <- extract_model_coefs(
  lm_lca_inc,
  rename_terms = TRUE,
  filter_terms = NULL
)

coef_plot_data_filtered_clean <- coef_plot_data_lca_all %>%
  filter(term %in% sum_terms) %>%
  filter(!is.na(term)) %>%
  mutate(term = factor(term, levels = rev(sum_terms)))

p_filtered <- coef_plot_data_filtered_clean %>%
  ggplot(aes(x = estimate, y = term, color = year, shape = year)) +
  scale_color_viridis_d(direction = -1, end = 0.85) +
  geom_vline(xintercept = 0, linetype = "dotted", color = "black", linewidth = 1) +
  geom_point(position = position_dodge(width = 0.6)) +
  geom_errorbar(aes(xmin = conf.low, xmax = conf.high),
    height = 0.2,
    position = position_dodge(width = 0.6),
    orientation = "y"
  ) +
  scale_x_continuous(labels = function(x) formatC(x, digits = 3, format = "f")) +
  labs(x = "Coefficient Estimate", y = NULL, color = "Year", shape = "Year") +
  theme_minimal(base_size = 18) +
  theme(
    text = element_text(family = "Times New Roman"),
    legend.position = "bottom",
    panel.grid.major = element_line(linetype = "dotted"),
    panel.grid.minor = element_line(linetype = "dotted"),
    # Legend text is held below base_size so six year entries still fit on
    # one row at the enlarged base font.
    legend.title = element_text(size = 15),
    legend.text = element_text(size = 13),
    # Pull the legend up toward the panel; the defaults scale with base_size
    # and leave a wide band of white space at base_size 18.
    legend.box.spacing = unit(0.15, "cm"),
    legend.margin = margin(t = 0, r = 0, b = 0, l = 0),
    plot.margin = margin(t = 5.5, r = 8, b = 2, l = 5.5)
  ) +
  guides(color = guide_legend(nrow = 1))

ggsave(
  here("fig", "coefplot_lca_det_sum.pdf"),
  plot = p_filtered,
  width = 7.5, height = 3.9,
  device = cairo_pdf
)
showtext_auto(FALSE)

# Structural change analysis ===================================================
## Within-operational ----------------------------------------------------------
### Redundant visualization; here just to extract the aggregate data
p <- overtime_viz(ces_final, "inc_lzstar", "pid2", nudge_y = 0) +
  scale_y_continuous(limits = c(-0.005, 0.1))

### Republicans
df <- p$data %>%
  filter(pid2 == "Republican") %>%
  rename(y = inc_lzstar)
summary(lm(y ~ year, data = df)) ## Significant at 0.01 level
set.seed(1234)
bp <- breakpoints(y ~ 1, data = df, h = 2)

summary(bp) # BIC, RSS, chosen number of breaks
breakdates(bp) # estimated break locations (by index)
safe_confint(bp)
df$year[breakpoints(bp)$breakpoints]
## 2020 for Republicans

### Democrats
df <- p$data %>%
  filter(pid2 == "Democrat") %>%
  rename(y = inc_lzstar)
summary(lm(y ~ year, data = df))
set.seed(1234)
bp <- breakpoints(y ~ 1, data = df, h = 2)

summary(bp)
breakdates(bp)
safe_confint(bp)
## No breakpoints

## Symbolic-operational --------------------------------------------------------
p <- overtime_viz(
  ces_final, "inc_lca_basic", "pid2",
  digits = 2, negative_adjust = TRUE
)

### Republicans
df <- p$data %>%
  filter(pid2 == "Republican") %>%
  rename(y = inc_lca_basic)
summary(lm(y ~ year, data = df)) ## Significant at 0.1 level
set.seed(1234)
bp <- breakpoints(y ~ 1, data = df, h = 2)

summary(bp)
breakdates(bp)
safe_confint(bp)
df$year[breakpoints(bp)$breakpoints]
## 2016

### Democrats
df <- p$data %>%
  filter(pid2 == "Democrat") %>%
  rename(y = inc_lca_basic)
summary(lm(y ~ year, data = df)) ## Significant at 0.05 level
set.seed(1234)
bp <- breakpoints(y ~ 1, data = df, h = 2)

summary(bp)
breakdates(bp)
safe_confint(bp)
df$year[breakpoints(bp)$breakpoints]
## 2016
