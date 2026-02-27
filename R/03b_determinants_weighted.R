source(here::here("R", "utilities.R"))
library(survey)
library(strucchange)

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

## Create survey design objects AFTER releveling factors
ces_svy <- ces_final %>%
  map(~ svydesign(ids = ~1, weights = ~weight, data = .x))

# Descriptives =================================================================
## Within-operational ideology (weighted)
ces_svy %>%
  map_dbl(
    ~ round(svymean(~inc_lzstar, .x, na.rm = TRUE)[[1]] * 100, digits = 1)
  )

## Symbolic-operational ideology (weighted)
ces_svy %>%
  map_dbl(
    ~ round(svymean(~inc_lca_basic, .x, na.rm = TRUE)[[1]] * 100, digits = 1)
  )

## table (weighted)
within <- ces_svy %>%
  map_dbl(~ round(svymean(~inc_lzstar, .x, na.rm = TRUE)[[1]] * 100, 1))
symop <- ces_svy %>%
  map_dbl(~ round(svymean(~inc_lca_basic, .x, na.rm = TRUE)[[1]] * 100, 1))

col_lab <- sub("^yr", "", names(within))
tab <- rbind(
  "Within-operational incongruence" = within,
  "Symbolic-operational incongruence" = symop
)
colnames(tab) <- col_lab
stargazer_summary(tab, "inc_ratios_weighted.tex", digits = 1)

## Tables
pid_order <- c("Democrat", "Independent", "Republican")

### Within-opr inc share by pid3 (weighted)
within_mat <- sapply(
  ces_svy,
  function(svy) {
    tb <- svytable(~ inc_lzstar + pid3, svy)
    tb <- round(prop.table(tb) * 100, digits = 2)
    tb["1", pid_order]
  }
)

rownames(within_mat) <- pid_order
colnames(within_mat) <- sub("^yr", "", names(ces_svy))

stargazer_summary(
  round(within_mat, 2), "sum_lzstar_pid3_weighted.tex",
  digits = 2
)

### Sym-opr inc share by pid3 (weighted)
symop_mat <- sapply(
  ces_svy,
  function(svy) {
    tb <- svytable(~ inc_lca_basic + pid3, svy)
    tb <- round(prop.table(tb) * 100, digits = 2)
    tb["1", pid_order]
  }
)
rownames(symop_mat) <- pid_order
colnames(symop_mat) <- sub("^yr", "", names(ces_svy))

stargazer_summary(round(symop_mat, 2), "sum_lca_pid3_weighted.tex", digits = 2)

### Within-operational (weighted, conditional on pid3)
within_mat <- sapply(
  ces_svy,
  function(svy) {
    tb <- svytable(~ inc_lzstar + pid3, svy)
    pt <- prop.table(tb, margin = 2) * 100
    pt["1", pid_order]
  }
)

### Symbolic-operational (weighted, conditional on pid3)
symop_mat <- sapply(
  ces_svy,
  function(svy) {
    tb <- svytable(~ inc_lca_basic + pid3, svy)
    pt <- prop.table(tb, margin = 2) * 100
    pt["1", pid_order]
  }
)

stargazer_summary(
  round(within_mat, 1), "cond_lzstar_pid3_weighted.tex",
  digits = 1
)

stargazer_summary(
  round(symop_mat, 1), "cond_lca_pid3_weighted.tex",
  digits = 1
)

## Are they statistically different? -------------------------------------------
## No evidence to reject the null in 2014: p-value = 0.2478
## In all other years, Republicans are more likely to be incongruent via
## a simple t-test (when other variables are accounted for, 2014 also)
# ces_final %>%
#  map(~ .x %>% filter(pid3 != "Independent")) %>%
#  map(~ t.test(.x$Incongruence ~ .x$pid3))

# What determines incongruence? ================================================
## Within-operational ideology--------------------------------------------------
lm_opr_inc_star <- ces_svy %>%
  map(
    ~ svyglm(
      inc_lzstar ~ pid3 +
        pid_strength + newsint + gender + age + race + educ + religion +
        media_tv + media_newspaper + state + income,
      design = .x
    )
  )
lm_opr_inc_star %>% map(summary)
lm_opr_inc_star <- postprocess_models(lm_opr_inc_star)

stargazer_regression(
  lm_opr_inc_star,
  dep_var_caption = "Within-operational Incongruence",
  outfile = "lm_opr_determinants_star_weighted.tex",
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
  geom_point(position = position_dodge(width = 0.6)) +
  geom_errorbar(aes(xmin = conf.low, xmax = conf.high),
    height = 0.2,
    position = position_dodge(width = 0.6),
    orientation = "y"
  ) +
  labs(x = "Coefficient Estimate", y = NULL) +
  theme_minimal(base_size = 15) +
  theme(
    text = element_text(family = "Times New Roman"),
    legend.position = "bottom"
  ) +
  guides(color = guide_legend(nrow = 1))

ggsave(
  here("fig", "coefplot_opr_det_star_sum_weighted.pdf"),
  plot = p_filtered,
  width = 7.5, height = 4,
  device = cairo_pdf
)

## Symbolic-operational---------------------------------------------------------
lm_lca_inc <- ces_svy %>%
  map(
    ~ svyglm(
      inc_lca_basic ~ pid3 +
        pid_strength + newsint + gender + age + race + educ + religion +
        media_tv + media_newspaper + state + income,
      design = .x
    )
  )
lm_lca_inc %>% map(summary)
lm_lca_inc <- postprocess_models(lm_lca_inc)

stargazer_regression(
  lm_lca_inc,
  dep_var_caption = "Symbolic-operational Incongruence",
  outfile = "lm_lca_determinants_weighted.tex",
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
  geom_point(position = position_dodge(width = 0.6)) +
  geom_errorbar(aes(xmin = conf.low, xmax = conf.high),
    height = 0.2,
    position = position_dodge(width = 0.6),
    orientation = "y"
  ) +
  labs(x = "Coefficient Estimate", y = NULL) +
  theme_minimal(base_size = 15) +
  theme(
    text = element_text(family = "Times New Roman"),
    legend.position = "bottom"
  ) +
  guides(color = guide_legend(nrow = 1))

ggsave(here("fig", "coefplot_lca_det_sum_weighted.pdf"),
  plot = p_filtered,
  width = 7.5, height = 4,
  device = cairo_pdf
)
showtext_auto(FALSE)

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

condprob <- imap_dfr(
  ces_svy,
  ~ {
    svy_sub <- subset(.x, pid3 == "Republican" & inc_lzstar == 1)
    coef(svymean(reformulate(issues), design = svy_sub, na.rm = TRUE)) %>%
      `*`(100) %>%
      round(1) %>%
      as_tibble_row()
  },
  .id = "year"
)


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
  out[cmp_vals > thresh_pct] <-
    sprintf("\\alert{%s}", out[cmp_vals > thresh_pct])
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
  file = here("tab", "cond_rep_inc_issue_weighted.tex")
)

# Structural change analysis ===================================================
## Helper function to safely call confint
safe_confint <- function(bp) {
  bps <- breakpoints(bp)$breakpoints
  if (length(bps) > 0 && !all(is.na(bps))) {
    confint(bp)
  } else {
    message("No breakpoints found")
  }
}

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
sctest(y ~ 1, data = df, type = "expF") # p-value for Table tab:weighted_breakpoint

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
sctest(y ~ 1, data = df, type = "expF") # p-value for Table tab:weighted_breakpoint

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
sctest(y ~ 1, data = df, type = "expF") # p-value for Table tab:weighted_breakpoint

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
sctest(y ~ 1, data = df, type = "expF") # p-value for Table tab:weighted_breakpoint
