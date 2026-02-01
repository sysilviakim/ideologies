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
lm_opr_inc <- postprocess_models(lm_opr_inc)

stargazer_regression(
  lm_opr_inc,
  dep_var_caption = "Within-Operational Incongruence",
  outfile = "lm_opr_determinants.tex",
  include_se = FALSE
)

## Coefficient plot (using extract_model_coefs utility)
coef_plot_data <- extract_model_coefs(
  lm_opr_inc,
  rename_terms = TRUE,
  filter_terms = key_terms
)

p_filtered <- coef_plot_data %>%
  ggplot(aes(x = estimate, y = term, color = year)) +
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

### lzstar ver -----------------------------------------------------------------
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
  dep_var_caption = "Within-Operational Incongruence",
  outfile = "lm_opr_determinants_star.tex",
  include_se = FALSE
)

## W-opr coefficient plot (using extract_model_coefs utility)
# Use if to load font regardless of system platform (MacOS vs. Windows)
if (Sys.info()[['sysname']] == "Darwin") {
  # MacOS
  font_add(
    family = "Times New Roman",
    regular = "/System/Library/Fonts/Supplemental/Times New Roman.ttf"
  )
} else if (Sys.info()[['sysname']] == "Windows") {
  # Windows
  font_add(
    family = "Times New Roman",
    regular = "C:/Windows/Fonts/times.ttf"
  )
}
showtext_auto()

# Extract all coefficients (for reuse with different term filters)
coef_plot_data_all <- extract_model_coefs(
  lm_opr_inc_star,
  rename_terms = TRUE,
  filter_terms = NULL
)

# Filter for key_terms
coef_plot_data <- coef_plot_data_all %>%
  filter(term %in% key_terms) %>%
  mutate(term = factor(term, levels = rev(key_terms)))

p_filtered <- coef_plot_data %>%
  ggplot(aes(x = estimate, y = term, color = year, shape = year)) +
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

## W-opr coefficient plot - succinct ver. (reusing coef_plot_data_all)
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
  geom_point(position = position_dodge(width = 0.6)) +
  geom_errorbarh(aes(xmin = conf.low, xmax = conf.high),
    height = 0.2,
    position = position_dodge(width = 0.6)
  ) +
  labs(x = "Coefficient Estimate", y = NULL) +
  theme_minimal(base_size = 15) +
  theme(
    text = element_text(family = "Times New Roman"),
    legend.position = "bottom"
  ) +
  guides(color = guide_legend(nrow = 1))

ggsave(here("fig", "coefplot_opr_det_star_sum.pdf"),
  plot = p_filtered,
  width = 7.5, height = 4,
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
lm_lca_inc <- postprocess_models(lm_lca_inc)

stargazer_regression(
  lm_lca_inc,
  dep_var_caption = "Symbolic-Operational Incongruence",
  outfile = "lm_lca_determinants.tex",
  include_se = FALSE
)

## Sym-opr coefficient plot - full ver. (using extract_model_coefs utility)
# Extract all coefficients (for reuse with different term filters)
coef_plot_data_lca_all <- extract_model_coefs(
  lm_lca_inc,
  rename_terms = TRUE,
  filter_terms = NULL
)

# Filter for key_terms
coef_plot_data_filtered_clean <- coef_plot_data_lca_all %>%
  filter(term %in% key_terms) %>%
  filter(!is.na(term)) %>%
  mutate(term = factor(term, levels = rev(key_terms)))

p_filtered <- coef_plot_data_filtered_clean %>%
  ggplot(aes(x = estimate, y = term, color = year, shape = year)) +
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

## Sym-opr coefficient plot -- succinct ver (reusing coef_plot_data_lca_all)
coef_plot_data_filtered_clean <- coef_plot_data_lca_all %>%
  filter(term %in% sum_terms) %>%
  filter(!is.na(term)) %>%
  mutate(term = factor(term, levels = rev(sum_terms)))

p_filtered <- coef_plot_data_filtered_clean %>%
  ggplot(aes(x = estimate, y = term, color = year, shape = year)) +
  scale_color_viridis_d(direction = -1, end = 0.85) +
  geom_point(position = position_dodge(width = 0.6)) +
  geom_errorbarh(aes(xmin = conf.low, xmax = conf.high),
    height = 0.2,
    position = position_dodge(width = 0.6)
  ) +
  labs(x = "Coefficient Estimate", y = NULL) +
  theme_minimal(base_size = 15) +
  theme(
    text = element_text(family = "Times New Roman"),
    legend.position = "bottom"
  ) +
  guides(color = guide_legend(nrow = 1))

ggsave(here("fig", "coefplot_lca_det_sum.pdf"),
  plot = p_filtered,
  width = 7.5, height = 4,
  device = cairo_pdf
)

# Which Issue Drives Republican Incongruence? ==================================
issues <- c(
  "health_repeal_aca",
  "gun_ban_rifles",
  "gun_concealed_carry",
  "immigration_legal",
  "abortion_unconditional",
  "environment_emissions",
  "environment_renewable",
  "environment_clean"
)

issue_labels <- c(
  health_repeal_aca      = "Repeal ACA",
  gun_ban_rifles         = "Ban assault rifles",
  gun_concealed_carry    = "Easier concealed-carry permits",
  immigration_legal      = "Grant legal status to immigrants",
  abortion_unconditional = "Unconditional right to abortion",
  environment_emissions  = "Regulate CO₂ emissions",
  environment_renewable  = "Require renewable fuels",
  environment_clean      = "Strengthen Clean Air/Water Act"
)

condprob <- ces_final %>%
  map_df(
    ~ .x %>%
      filter(pid3 == "Republican", inc_lzstar == 1) %>%
      summarise(across(all_of(issues), ~ mean(.x == 1, na.rm = TRUE))),
    .id = "year"
  ) %>%
  mutate(across(-year, ~ round(.x * 100, 1)))


condprob <- condprob %>%
  mutate(year = gsub("yr", "", year)) %>%
  pivot_longer(-year, names_to = "issue", values_to = "prob") %>%
  mutate(issue = issue_labels[issue])

condprob <- condprob %>%
  pivot_wider(names_from = year, values_from = prob) %>%
  rename(Issue = issue)

df <- as.data.frame(condprob)

# Choose 50% threshold
thresh_pct <- 50

# Which columns are numeric in the original data?
num_cols <- vapply(df, is.numeric, logical(1))

# Helper: detect if a numeric column is proportions (0–1) or percents (0–100)
is_proportion <- function(x) {
  is.finite(max(x, na.rm = TRUE)) && max(x, na.rm = TRUE) <= 1
}

# Format one numeric column to character, adding \alert{} if > 50%
fmt_num_col <- function(col) {
  prop <- is_proportion(col)
  shown_vals <- if (prop) 100 * col else col # what we print
  cmp_vals <- if (prop) 100 * col else col # what we compare
  out <- sprintf("%.1f", shown_vals) # one decimal place
  out[cmp_vals > thresh_pct] <- sprintf("\\alert{%s}", out[cmp_vals > thresh_pct])
  out
}

# Build a printed data.frame of characters for numeric cols
df_fmt <- df
if (any(num_cols)) {
  df_fmt[num_cols] <- lapply(df[num_cols], fmt_num_col)
}
if (any(!num_cols)) {
  df_fmt[!num_cols] <- lapply(df_fmt[!num_cols], as.character)
}

# Alignment: row name (l) + first col left, rest right
align_vec <- c("l", "l", rep("r", ncol(df_fmt) - 1))

tab <- xtable(df_fmt, align = align_vec)

print(
  tab,
  include.rownames = FALSE,
  floating = FALSE,
  booktabs = TRUE,
  sanitize.text.function = identity, # keep \alert{}
  file = here("tab", "cond_rep_inc_issue.tex")
)
