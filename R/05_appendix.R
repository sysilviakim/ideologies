source(here::here("R", "utilities.R"))

# Setup ========================================================================
load(here("data", "tidy", "ces_final.Rda"))
load(here("data", "tidy", "ces_succinct.Rda"))
load(here("data", "tidy", "crosswalk.Rda"))

out_dir <- here("output")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

LZSTAR_CUT_05 <- -1.645 ## bottom 5% under N(0, 1); main-text threshold
LZSTAR_CUT_10 <- -1.282 ## bottom 10%, the relaxed alternative cutoff

# Partisan share descriptives ==================================================
## Setup & Data Prep -----------------------------------------------------------
df_full <- suppressWarnings(
  ces_succinct %>%
    bind_rows(.id = "year_label")
) %>%
  mutate(year = as.numeric(gsub("yr", "", year_label)))

## 1. Figure A: Partisan Share Over Time (True Composition) --------------------
partisan_trend_full <- df_full %>%
  filter(!is.na(pid3)) %>%
  count(year, pid3) %>%
  group_by(year) %>%
  mutate(
    share = n / sum(n),
    se = sqrt((share * (1 - share)) / n),
    lower = share - 1.96 * se,
    upper = share + 1.96 * se
  ) %>%
  ungroup()

p_partisan_share <- ggplot(
  partisan_trend_full,
  aes(x = year, y = share, color = pid3, group = pid3, shape = pid3)
) +
  geom_line() +
  geom_point(size = 2) +
  geom_errorbar(aes(ymin = lower, ymax = upper), width = 0.2) +
  geom_text(aes(label = scales::percent(share, accuracy = 0.1)),
    vjust = -1.5, size = 3, show.legend = FALSE, family = "serif"
  ) +
  scale_color_manual(values = pid3_color) +
  scale_y_continuous(
    labels = scales::percent_format(accuracy = 1),
    limits = c(0, 0.6)
  ) +
  scale_x_continuous(breaks = analysis_years) +
  labs(x = "Year", y = "Proportion", color = NULL, shape = NULL) +
  theme_bw() +
  theme(text = element_text(family = "serif"), legend.position = "bottom")

ggsave(
  here("fig", "partisan_share_full.pdf"),
  p_partisan_share,
  width = 6.5, height = 4
)

## 2. Figure B: Republican Ideology --------------------------------------------
rep_ideo_trend_full <- df_full %>%
  filter(pid3 == "Republican") %>%
  mutate(
    ideo_cat = case_when(
      grepl("Liberal", ideo7) ~ "Liberal",
      grepl("Conservative", ideo7) ~ "Conservative",
      grepl("Moderate|Middle", ideo7) ~ "Moderate",
      TRUE ~ NA_character_
    )
  ) %>%
  filter(!is.na(ideo_cat)) %>%
  count(year, ideo_cat) %>%
  group_by(year) %>%
  mutate(
    share = n / sum(n),
    se = sqrt((share * (1 - share)) / n),
    lower = share - 1.96 * se,
    upper = share + 1.96 * se
  ) %>%
  ungroup()

p_rep_sorting <- ggplot(
  rep_ideo_trend_full,
  aes(x = year, y = share, color = ideo_cat, group = ideo_cat, shape = ideo_cat)
) +
  geom_line() +
  geom_point(size = 2) +
  geom_errorbar(aes(ymin = lower, ymax = upper), width = 0.2) +
  geom_text(aes(label = scales::percent(share, accuracy = 0.1)),
    vjust = -1.5, size = 3, show.legend = FALSE, family = "serif"
  ) +
  scale_color_manual(values = pid3_color) +
  scale_y_continuous(
    labels = scales::percent_format(accuracy = 1),
    limits = c(0, 1)
  ) +
  scale_x_continuous(breaks = analysis_years) +
  labs(
    x = "Year", y = "Proportion (within Republicans)",
    color = NULL, shape = NULL
  ) +
  theme_bw() +
  theme(
    text = element_text(family = "serif"),
    legend.position = "bottom"
  )

ggsave(
  here("fig", "rep_sorting_full.pdf"), p_rep_sorting,
  width = 6.5, height = 4
)

## 3. Figure C: Democrat Ideology ----------------------------------------------
dem_ideo_trend_full <- df_full %>%
  filter(pid3 == "Democrat") %>%
  mutate(
    ideo_cat = case_when(
      grepl("Liberal", ideo7) ~ "Liberal",
      grepl("Conservative", ideo7) ~ "Conservative",
      grepl("Moderate|Middle", ideo7) ~ "Moderate",
      TRUE ~ NA_character_
    )
  ) %>%
  filter(!is.na(ideo_cat)) %>%
  count(year, ideo_cat) %>%
  group_by(year) %>%
  mutate(
    share = n / sum(n),
    se = sqrt((share * (1 - share)) / n),
    lower = share - 1.96 * se,
    upper = share + 1.96 * se
  ) %>%
  ungroup()

p_dem_sorting <- ggplot(
  dem_ideo_trend_full,
  aes(x = year, y = share, color = ideo_cat, group = ideo_cat, shape = ideo_cat)
) +
  geom_line() +
  geom_point(size = 2) +
  geom_errorbar(aes(ymin = lower, ymax = upper), width = 0.2) +
  geom_text(aes(label = scales::percent(share, accuracy = 0.1)),
    vjust = -1.5, size = 3, show.legend = FALSE, family = "serif"
  ) +
  scale_color_manual(values = pid3_color) +
  scale_y_continuous(
    labels = scales::percent_format(accuracy = 1),
    limits = c(0, 1)
  ) +
  scale_x_continuous(breaks = analysis_years) +
  labs(
    x = "Year", y = "Proportion (within Democrats)",
    color = NULL, shape = NULL
  ) +
  theme_bw() +
  theme(
    text = element_text(family = "serif"),
    legend.position = "bottom"
  )

ggsave(
  here("fig", "dem_sorting_full.pdf"), p_dem_sorting,
  width = 6.5, height = 4
)

# Correlation ==================================================================
## correlation between opr incongruence and sym-opr incongruence

## Binary measure (bottom 5% cutoff)
inc_cor_binary <- function(df, group_label = "All") {
  df %>%
    filter(!is.na(inc_lzstar), !is.na(inc_lca_basic)) %>%
    summarise(
      n = n(),
      cor = cor(inc_lzstar, inc_lca_basic),
      .groups = "drop"
    ) %>%
    mutate(group = group_label)
}

## Continuous measure
inc_cor_continuous <- function(df, group_label = "All") {
  df %>%
    filter(!is.na(negative_lzstar), !is.na(inc_lca_basic)) %>%
    summarise(
      n = n(),
      cor = cor(negative_lzstar, inc_lca_basic),
      .groups = "drop"
    ) %>%
    mutate(group = group_label)
}

## Helper to build correlation table
build_cor_table <- function(cor_func) {
  correlation_by_year <- ces_final %>%
    imap_dfr(~ {
      all <- cor_func(.x, "All")
      dem <- cor_func(filter(.x, pid3 == "Democrat"), "Democrat")
      rep <- cor_func(filter(.x, pid3 == "Republican"), "Republican")
      ind <- cor_func(filter(.x, pid3 == "Independent"), "Independent")

      bind_rows(all, dem, rep, ind) %>%
        mutate(year = .y)
    }) %>%
    select(year, group, cor, n)

  correlation_by_year <- correlation_by_year %>%
    mutate(year = as.numeric(gsub("yr", "", year)))

  cor_n_table <- correlation_by_year %>%
    pivot_wider(
      names_from = year,
      values_from = c(cor, n),
      names_glue = "{year}_{.value}"
    ) %>%
    arrange(
      factor(
        group,
        levels = c("All", "Democrat", "Republican", "Independent")
      )
    ) %>%
    mutate(across(where(is.numeric), \(x) round(x, 3)))

  cor_n_table <- cor_n_table %>%
    select(
      group,
      `2014_cor`, `2014_n`,
      `2016_cor`, `2016_n`,
      `2018_cor`, `2018_n`,
      `2020_cor`, `2020_n`,
      `2022_cor`, `2022_n`,
      `2024_cor`, `2024_n`
    )

  new_colnames <- c(" ", rep(c("r", "N"), times = 6))
  colnames(cor_n_table) <- new_colnames
  cor_n_table
}

## Binary measure table (bottom 5% cutoff)
cor_table_binary <- build_cor_table(inc_cor_binary)
cor_table_binary %>%
  kbl(
    format = "latex",
    booktabs = TRUE,
    align = "lcccccccccccccc",
    escape = TRUE
  ) %>%
  add_header_above(
    c(
      " " = 1,
      "2014" = 2,
      "2016" = 2,
      "2018" = 2,
      "2020" = 2,
      "2022" = 2,
      "2024" = 2
    )
  ) %>%
  save_kable("tab/corr_overtime.tex")

## Continuous measure table
cor_table_continuous <- build_cor_table(inc_cor_continuous)
cor_table_continuous %>%
  kbl(
    format = "latex",
    booktabs = TRUE,
    align = "lcccccccccccccc",
    escape = TRUE
  ) %>%
  add_header_above(
    c(
      " " = 1,
      "2014" = 2,
      "2016" = 2,
      "2018" = 2,
      "2020" = 2,
      "2022" = 2,
      "2024" = 2
    )
  ) %>%
  save_kable("tab/corr_overtime_con.tex")

# MCMC =========================================================================
## Data sampling ---------------------------------------------------------------
set.seed(1234)

# To ensure computational efficiency for MCMC, draw a random sample of 1,000
# respondents per survey wave.
# In total, 1000 * 6 = 6000 respondents
mcmc_sample <- ces_final %>%
  map_dfr(~ sample_n(.x, 1000), .id = "year")

# Response matrix for the 8 policy issues (NA omit)
mcmc_matrix <- mcmc_sample %>%
  select(
    health_repeal_aca, gun_ban_rifles, gun_concealed_carry,
    immigration_legal, abortion_unconditional, environment_emissions,
    environment_renewable, environment_clean
  ) %>%
  na.omit() %>%
  as.matrix()

## Bayesian IRT model estimation -----------------------------------------------
# Using MCMCpack::MCMCirt1d for a one-dimensional IRT
# Constraints: Set 'health_repeal_aca' + for ideology direction
fit_robust <- MCMCirt1d(
  mcmc_matrix,
  theta.constraints = list(health_repeal_aca = "+"),
  burnin = 1000, # get rid of first 1,000 iterations
  mcmc = 5000, # total MCMC iterations after burn-in
  thin = 10, # Keep every 10th sample to reduce autocorrelation
  verbose = 500,
  store.ability = TRUE,
  store.item = TRUE
)

## Convergence Diagnostics -----------------------------------------------------
### 1. Visual Inspection -------------------------------------------------------
# Trace plots and density plots for item parameters
# plot(fit_robust)
summary(fit_robust)

mcmc_samples <- as.mcmc(fit_robust)

### 2. Effective Sample Size (ESS) ---------------------------------------------
# Ensures the MCMC chain provided enough independent information
# (Target > 100-500)
ess_values <- effectiveSize(mcmc_samples)
summary(ess_values)

### 3. Geweke Diagnostic -------------------------------------------------------
# Tests for convergence by comparing the mean of the start and end of the chain.
# Z-scores within [-1.96, 1.96] indicate that the chain has converged.
gw_res <- geweke.diag(mcmc_samples)

# Check convergence for item parameters (first 16 parameters)
head(gw_res$z, 16)

# Calculate the failure ratio (proportion of parameters with |Z| > 1.96)
# A ratio around or below 5% suggests excellent global convergence.
fail_ratio <- mean(abs(gw_res$z) > 1.96, na.rm = TRUE)
cat("Convergence failure ratio: ", round(fail_ratio * 100, 2), "%")

## Correlation Analysis (MLE vs. MCMC) -----------------------------------------

# Clean the original sample to match the rows used in the MCMC matrix
mcmc_sample_clean <- mcmc_sample %>%
  filter(
    complete.cases(select(
      .,
      health_repeal_aca, gun_ban_rifles, gun_concealed_carry,
      immigration_legal, abortion_unconditional, environment_emissions,
      environment_renewable, environment_clean
    ))
  )

# Extract posterior means of 'theta' (latent ideology scores)
# for each respondent
theta_mcmc <- colMeans(fit_robust[, grep("theta", colnames(fit_robust))])
mcmc_sample_clean$theta_mcmc <- theta_mcmc

# Align the polarity of MCMC scores with MLE scores
# (IRT models are identified up to a sign change;
# we flip the sign to match direction)
mcmc_sample_clean$theta_mcmc_rev <- -mcmc_sample_clean$theta_mcmc

# Calculate final correlation between MLE ability scores
# and MCMC posterior means
final_cor_positive <- cor(
  mcmc_sample_clean$ability_lzstar,
  mcmc_sample_clean$theta_mcmc_rev
)

cat("Final Correlation (MLE vs. MCMC): ", round(final_cor_positive, 4))

## MCMC Correlation Plot -------------------------------------------------------
p_mcmc_cor <- ggplot(
  mcmc_sample_clean,
  aes(x = ability_lzstar, y = theta_mcmc_rev)
) +
  geom_point(alpha = 0.3, size = 1) +
  geom_smooth(method = "lm", color = "red", se = FALSE) +
  annotate(
    "text",
    x = min(mcmc_sample_clean$ability_lzstar, na.rm = TRUE) + 0.5,
    y = max(mcmc_sample_clean$theta_mcmc_rev, na.rm = TRUE) - 0.3,
    label = paste0("r = ", round(final_cor_positive, 4)),
    hjust = 0, size = 5, family = "serif"
  ) +
  labs(
    x = "MLE Ability Estimates",
    y = "MCMC Posterior Means"
  ) +
  theme_bw() +
  theme(
    text = element_text(family = "serif"),
    panel.grid.minor = element_blank()
  )

ggsave(
  here("fig", "mcmc_correlation_plot.pdf"),
  p_mcmc_cor,
  width = 6, height = 5
)

# LCA Class Selection ==========================================================
## Fit K = 1..4 class models per year; compare BIC and AIC to justify K = 2.
## ces_lca already has the +1 encoding and na.omit applied by 02_ideological.R
load(here("data", "tidy", "ces_lca.Rda"))

lca_fit_stats <- imap_dfr(
  ces_lca,
  ~ {
    df <- .x
    year_label <- .y
    map_dfr(
      1:4,
      function(k) {
        set.seed(20140101)
        ## ces_lca is stored 0/1; poLCA requires 1/2 encoding
        fit <- poLCA(
          cbind(
            health_repeal_aca, gun_ban_rifles,
            gun_concealed_carry, immigration_legal,
            abortion_unconditional,
            environment_emissions, environment_renewable,
            environment_clean
          ) ~ 1,
          data = df %>% mutate(across(all_of(issue_selected), ~ .x + 1L)),
          nclass = k,
          verbose = FALSE
        )
        tibble(
          year = gsub("yr", "", year_label),
          nclass = k,
          aic = fit$aic,
          bic = fit$bic,
          llik = fit$llik,
          npar = fit$npar
        )
      }
    )
  }
)

## Wide tables: rows = years, cols = K
lca_bic_wide <- lca_fit_stats %>%
  select(year, nclass, bic) %>%
  pivot_wider(names_from = nclass, values_from = bic, names_prefix = "K=") %>%
  arrange(year)

lca_aic_wide <- lca_fit_stats %>%
  select(year, nclass, aic) %>%
  pivot_wider(names_from = nclass, values_from = aic, names_prefix = "K=") %>%
  arrange(year)

message("BIC by year and number of classes:")
print(lca_bic_wide)

message("AIC by year and number of classes:")
print(lca_aic_wide)

## BIC-preferred K per year
lca_preferred <- lca_fit_stats %>%
  group_by(year) %>%
  slice_min(bic, n = 1) %>%
  select(year, nclass, bic)

message("BIC-preferred K per year:")
print(lca_preferred)

## Export BIC table for SI
lca_bic_mat <- lca_bic_wide %>%
  column_to_rownames("year") %>%
  as.matrix() %>%
  round(0)

# Wrap the K= headers in math mode so the SI renders $K=1$, not K=1
colnames(lca_bic_mat) <- paste0("$", colnames(lca_bic_mat), "$")

stargazer_summary(lca_bic_mat, "lca_class_selection_bic.tex", digits = 0)

# stargazer escapes the dollars above into \$, which would print literal $
# signs. Unescape so the headers render as math.
bic_tex <- here("tab", "lca_class_selection_bic.tex")
writeLines(gsub("\\$", "$", readLines(bic_tex), fixed = TRUE), bic_tex)

# Logit Robustness Check =======================================================
## OLS (LPM) estimates may predict outside [0,1] when outcome prevalence is
## low (1.8%--8.2% for within-operational incongruence). We replicate both
## determinants analyses using logit to confirm substantive conclusions hold.

logit_opr_inc <- ces_final %>%
  map(
    ~ glm(
      inc_lzstar ~ pid3 +
        pid_strength + newsint + gender + age + race + educ + religion +
        media_tv + media_newspaper + state + income,
      data = .x,
      family = binomial("logit")
    )
  )
logit_opr_inc <- postprocess_models(logit_opr_inc)

stargazer_regression(
  logit_opr_inc,
  dep_var_caption = "Within-operational Incongruence",
  outfile         = "logit_opr_determinants.tex",
  include_se      = FALSE
)

logit_lca_inc <- ces_final %>%
  map(
    ~ glm(
      inc_lca_basic ~ pid3 +
        pid_strength + newsint + gender + age + race + educ + religion +
        media_tv + media_newspaper + state + income,
      data = .x,
      family = binomial("logit")
    )
  )
logit_lca_inc <- postprocess_models(logit_lca_inc)

stargazer_regression(
  logit_lca_inc,
  dep_var_caption = "Symbolic-operational Incongruence",
  outfile         = "logit_lca_determinants.tex",
  include_se      = FALSE
)

# Symbolic Moderate Exclusion ==================================================
## Symbolic-operational incongruence is undefined for respondents who select
## "Moderate" or "Middle of the road" on the 7-point ideology scale. This
## section reports what fraction of each party-wave falls into that excluded
## category, so readers can assess whether changes in moderate share confound
## the observed decline in symbolic-operational incongruence over time.

# [Part 1]: Share of Respondents Excluded as Symbolic Moderates
moderate_pct <- bind_rows(
  # Overall row (all respondents with non-missing ideo7)
  df_full %>%
    filter(!is.na(ideo7)) %>%
    mutate(is_moderate = grepl("Moderate|Middle", ideo7)) %>%
    group_by(year) %>%
    summarise(
      party = "All",
      pct = mean(is_moderate) * 100,
      n = n(),
      .groups = "drop"
    ),
  # By pid3
  df_full %>%
    filter(!is.na(ideo7), !is.na(pid3)) %>%
    mutate(is_moderate = grepl("Moderate|Middle", ideo7)) %>%
    group_by(year, pid3) %>%
    summarise(
      pct = mean(is_moderate) * 100,
      n = n(),
      .groups = "drop"
    ) %>%
    rename(party = pid3)
) %>%
  mutate(
    party = factor(party,
      levels = c("All", "Democrat", "Republican", "Independent")
    )
  ) %>%
  arrange(year, party)

## Wide format: rows = year, columns = party group
moderate_pct_wide <- moderate_pct %>%
  select(year, party, pct) %>%
  pivot_wider(names_from = party, values_from = pct) %>%
  mutate(across(where(is.numeric), \(x) round(x, 1)))

moderate_pct_wide %>%
  kbl(
    format = "latex",
    booktabs = TRUE,
    align = "lcccc",
    col.names = c("Year", "All", "Democrat", "Republican", "Independent"),
    escape = TRUE
  ) %>%
  save_kable(here("tab", "moderate_exclusion.tex"))

## [Part 2]: Operational Ideolgy of Symbolic Moderates

# LCA for operational ideology diagnosis
policy_vars <- c(
  "health_repeal_aca", "gun_ban_rifles", "gun_concealed_carry",
  "immigration_legal", "abortion_unconditional", "environment_emissions",
  "environment_renewable", "environment_clean"
)

# collapse 7-point ideology into a 3-category factor
df_lca_input <- df_full %>%
  filter(pid3 %in% c("Democrat", "Republican")) %>%
  mutate(
    symbolic3 = case_when(
      grepl("Liberal", ideo7, ignore.case = TRUE) ~ "Liberal",
      grepl("Conservative", ideo7, ignore.case = TRUE) ~ "Conservative",
      grepl("Moderate|Middle", ideo7, ignore.case = TRUE) ~ "Moderate",
      TRUE ~ NA_character_
    ),
    symbolic3 = factor(symbolic3, levels = c("Liberal", "Moderate", "Conservative"))
  ) %>%
  filter(!is.na(symbolic3)) %>%
  drop_na(all_of(policy_vars)) %>%
  mutate(across(all_of(policy_vars), ~ as.integer(as.numeric(.x)) + 1))

set.seed(1234)
lca_formula <- as.formula(paste("cbind(", paste(policy_vars, collapse = ", "), ") ~ 1"))
lca_table_model <- poLCA(lca_formula, data = df_lca_input, nclass = 2, verbose = FALSE)

df_lca_input$predclass <- lca_table_model$predclass

# Identify the "Liberal" class using ideological purists or Democratic baseline dominance
if ("pure" %in% colnames(df_lca_input) && any(df_lca_input$pure == 1, na.rm = TRUE)) {
  liberal_class_num <- df_lca_input %>%
    filter(pure == 1) %>%
    count(predclass) %>%
    arrange(desc(n)) %>%
    slice(1) %>%
    pull(predclass)
} else {
  # The highest concentration of Democrats as "Liberal"
  liberal_class_num <- df_lca_input %>%
    filter(pid3 == "Democrat") %>%
    count(predclass) %>%
    arrange(desc(n)) %>%
    slice(1) %>%
    pull(predclass)
}

df_table_final <- df_lca_input %>%
  mutate(
    operational_lca = if_else(predclass == liberal_class_num, "Liberal", "Conservative")
  )

table_output <- df_table_final %>%
  group_by(pid3, symbolic3, operational_lca) %>%
  tally() %>%
  group_by(pid3, symbolic3) %>%
  mutate(percentage = n / sum(n) * 100) %>%
  ungroup()

table_wide <- table_output %>%
  mutate(cell_value = paste0(sprintf("%.1f", percentage), "%")) %>%
  select(pid3, symbolic3, operational_lca, cell_value) %>%
  pivot_wider(names_from = operational_lca, values_from = cell_value) %>%
  rename(
    `Party` = pid3,
    `Symbolic Ideology` = symbolic3,
    `Operational: Conservative` = Conservative,
    `Operational: Liberal` = Liberal
  )

table_df <- as.data.frame(table_wide)

stargazer(table_df,
  summary = FALSE,
  float = FALSE,
  header = FALSE,
  type = "latex",
  out = here::here("tab", "pid_ideo_distribution.tex"),
  rownames = FALSE
)

# Overlap Between Incongruence Types (Democrats and Republicans) ===============
## Cross-tabulate within-operational (inc_lzstar) and symbolic-operational
## (inc_lca_basic) incongruence within each party to assess whether the two
## trends reflect the same individuals or distinct subgroups.
## Symbolic moderates are excluded from inc_lca_basic by design; only
## partisans with non-missing values on both measures are included.

overlap_colors <- c(
  "Both"                                   = "#1B9E77",
  "Within-operational incongruence only"   = "#7570B3",
  "Symbolic-operational incongruence only" = "#E6AB02"
)

partisan_overlap_long <- ces_final %>%
  imap_dfr(~ {
    .x %>%
      filter(
        pid3 %in% c("Democrat", "Republican"),
        !is.na(inc_lzstar),
        !is.na(inc_lca_basic)
      ) %>%
      mutate(
        overlap_type = case_when(
          inc_lzstar == 1 & inc_lca_basic == 1 ~ "Both",
          inc_lzstar == 1 & inc_lca_basic == 0 ~
            "Within-operational incongruence only",
          inc_lzstar == 0 & inc_lca_basic == 1 ~
            "Symbolic-operational incongruence only",
          TRUE ~ "Neither"
        )
      ) %>%
      count(pid3, overlap_type) %>%
      group_by(pid3) %>%
      mutate(
        share = n / sum(n),
        se    = sqrt((share * (1 - share)) / n),
        lower = share - 1.96 * se,
        upper = share + 1.96 * se,
        year  = as.numeric(gsub("yr", "", .y))
      ) %>%
      ungroup()
  })

## Figure: faceted by party; excludes "Neither" for legibility
p_partisan_overlap <- partisan_overlap_long %>%
  filter(overlap_type != "Neither") %>%
  mutate(
    overlap_type = factor(
      overlap_type,
      levels = c(
        "Both",
        "Within-operational incongruence only",
        "Symbolic-operational incongruence only"
      )
    ),
    pid3 = factor(pid3, levels = c("Democrat", "Republican"))
  ) %>%
  ggplot(aes(
    x = year, y = share,
    color = overlap_type, group = overlap_type, shape = overlap_type
  )) +
  geom_line() +
  geom_point(size = 2) +
  geom_errorbar(aes(ymin = lower, ymax = upper), width = 0.2) +
  geom_text_repel(
    aes(label = scales::percent(share, accuracy = 0.1)),
    size = 3, show.legend = FALSE, family = "serif",
    direction = "y", nudge_y = 0.01,
    min.segment.length = Inf, seed = 42
  ) +
  scale_color_manual(values = overlap_colors) +
  scale_y_continuous(
    labels = scales::percent_format(accuracy = 1),
    limits = c(0, 0.45)
  ) +
  scale_x_continuous(breaks = analysis_years) +
  facet_wrap(~pid3) +
  labs(
    x = "Year",
    y = "Proportion (within party)",
    color = NULL, shape = NULL
  ) +
  theme_bw() +
  theme(
    text = element_text(family = "serif"),
    legend.position = "bottom",
    # Trim the white band between panel and legend, and the outer padding.
    legend.box.spacing = unit(0.1, "cm"),
    legend.margin = margin(t = 0, r = 0, b = 0, l = 0),
    legend.box.margin = margin(t = 0, r = 0, b = 0, l = 0),
    plot.margin = margin(t = 3, r = 5, b = 2, l = 3)
  )

# Exported narrower than the 6.5in text block it is scaled into, so the
# default 11pt theme font renders near body size instead of shrinking.
ggsave(
  here("fig", "partisan_both_incongruence.pdf"),
  p_partisan_overlap,
  width = 7, height = 3.5
)

# Symbolic Moderates: Full Symbolic x Operational Distribution =================
## The main-analysis LCA drops symbolic moderates via na.omit() on
## `symbolic`, so they have no operational class. Refit the 2-class LCA on
## all respondents with complete policy items, anchored as in 02.
ces_lca_full <- ces_final %>%
  map(
    ~ .x %>%
      select(ID, all_of(issue_selected), ideo7, pid2, pid3, pure) %>%
      drop_na(all_of(issue_selected), ideo7) %>%
      mutate(across(all_of(issue_selected), ~ as.integer(.x + 1)))
  )

set.seed(1234)
lca_full <- ces_lca_full %>%
  map(
    ~ poLCA(
      cbind(
        health_repeal_aca, gun_ban_rifles,
        gun_concealed_carry, immigration_legal,
        abortion_unconditional, environment_emissions,
        environment_renewable, environment_clean
      ) ~ 1,
      data = .x,
      nclass = 2
    )
  )

ces_lca_full <- ces_lca_full %>%
  imap(
    ~ {
      out <- .x %>% mutate(predclass_full = lca_full[[.y]]$predclass)
      anchor <- anchor_lca_class(out$predclass_full, out$pure)
      out %>%
        mutate(
          operational_full = if_else(
            predclass_full == anchor, "Liberal", "Conservative"
          ),
          symbolic3 = case_when(
            grepl("Liberal", ideo7) ~ "Liberal",
            grepl("Moderate|Middle", ideo7) ~ "Moderate",
            grepl("Conservative", ideo7) ~ "Conservative"
          )
        )
    }
  )

sym_op <- ces_lca_full %>%
  imap_dfr(
    ~ .x %>%
      filter(!is.na(symbolic3)) %>%
      mutate(year = as.numeric(gsub("yr", "", .y))) %>%
      rename(operational_basic = operational_full)
  )

sym_op_table <- sym_op %>%
  count(symbolic3, operational_basic) %>%
  group_by(symbolic3) %>%
  mutate(row_pct = n / sum(n) * 100) %>%
  ungroup() %>%
  mutate(
    cell = paste0(
      formatC(n, big.mark = ","), " (",
      formatC(row_pct, digits = 1, format = "f"), "\\%)"
    )
  ) %>%
  select(symbolic3, operational_basic, cell) %>%
  pivot_wider(names_from = operational_basic, values_from = cell) %>%
  mutate(
    symbolic3 = factor(
      symbolic3,
      levels = c("Liberal", "Moderate", "Conservative")
    )
  ) %>%
  arrange(symbolic3) %>%
  rename(`Symbolic ideology` = symbolic3)

saveRDS(sym_op_table, file.path(out_dir, "sym3_op2_distribution.rds"))

print(
  xtable(sym_op_table, align = "llcc"),
  include.rownames = FALSE,
  comment = FALSE,
  floating = FALSE,
  booktabs = TRUE,
  sanitize.text.function = identity,
  file = here("tab", "sym3_op2_distribution.tex")
)

## Among symbolic moderates who identify with a party, a mismatch is a
## Democrat scored operationally conservative, or a Republican liberal.
ces_moderates <- ces_lca_full %>%
  map(
    ~ .x %>%
      filter(symbolic3 == "Moderate", !is.na(pid2)) %>%
      mutate(
        inc_party_op_mod = case_when(
          pid2 == "Democrat" & operational_full == "Conservative" ~ 1,
          pid2 == "Republican" & operational_full == "Liberal" ~ 1,
          TRUE ~ 0
        )
      )
  )

moderates_trend <- ces_moderates %>%
  imap_dfr(
    ~ .x %>%
      group_by(pid2) %>%
      summarise(
        mismatch = mean(inc_party_op_mod) * 100,
        n = n(),
        .groups = "drop"
      ) %>%
      mutate(year = as.numeric(gsub("yr", "", .y)))
  )
saveRDS(moderates_trend, file.path(out_dir, "moderates_partisan_op_trend.rds"))

p_moderates <- overtime_viz(
  ces_moderates, "inc_party_op_mod", "pid2",
  ymax = 0.6, nudge_y = 0.012
)
pdf(here("fig", "inc_party_op_moderates_pid2.pdf"), width = 5.2, height = 3.0)
showtext_begin()
print(p_moderates + theme(text = element_text(family = "serif")))
showtext_end()
dev.off()

# Relaxed lz* Threshold (Bottom 10%) ===========================================
ces_lz10 <- ces_final %>%
  map(~ .x %>% mutate(inc_lzstar10 = if_else(lzstar < LZSTAR_CUT_10, 1, 0)))

p_lz10 <- overtime_viz(ces_lz10, "inc_lzstar10", "pid3", nudge_y = 0.004)
pdf(here("fig", "inc_pf_lzstar10_pid3.pdf"), width = 5.2, height = 3.0)
showtext_begin()
print(p_lz10 + theme(text = element_text(family = "Times New Roman")))
showtext_end()
dev.off()

# Economic-Item Robustness: Minimum Wage, 2016--2022 ===========================
## Rerun the 2PL IRT + lz* pipeline on nine items (the eight main-text items
## plus minimum wage), over the four waves where that item exists.
minwage_years <- paste0("yr", seq(2016, 2022, 2))
issue_minwage <- c(issue_selected, "minimum_wage")

ces_mw <- ces_succinct[minwage_years] %>%
  imap(
    ~ .x %>%
      mutate(
        ## Direction-code exactly as in 02_ideological_incongruence.R:
        ## 1 = liberal/Democratic-leaning response
        health_repeal_aca =
          if_else(health_repeal_aca == "Support", 0, 1),
        gun_ban_rifles =
          if_else(gun_ban_rifles == "Support", 1, 0),
        gun_concealed_carry =
          if_else(gun_concealed_carry == "Support", 0, 1),
        immigration_legal =
          if_else(immigration_legal == "Support", 1, 0),
        abortion_unconditional =
          if_else(abortion_unconditional == "Support", 1, 0),
        environment_emissions =
          if_else(environment_emissions == "Support", 1, 0),
        environment_renewable =
          if_else(environment_renewable == "Support", 1, 0),
        environment_clean =
          if_else(environment_clean == "Support", 1, 0),
        minimum_wage =
          if_else(minimum_wage == "Support", 1, 0)
      ) %>%
      mutate(ID = str_pad(row_number(), pad = "0", width = 5)) %>%
      select(ID, all_of(issue_minwage), pid3)
  )

mw_mat <- ces_mw %>%
  map(~ .x %>% select(all_of(issue_minwage))) %>%
  bind_rows(.id = "year")

set.seed(1234)
lz_out_mw <- PerFit.PFS(
  as.matrix(mw_mat %>% select(-year)),
  method = c("lz", "lzstar"), simplified = FALSE
)
saveRDS(lz_out_mw, file.path(out_dir, "lz_out_minwage_2016_2022.rds"))

mw_scores <- mw_mat %>%
  mutate(lzstar_mw = lz_out_mw[[2]]$PFscores$PFscores)

ces_mw <- ces_mw %>%
  imap(
    ~ .x %>%
      mutate(
        lzstar_mw = mw_scores %>% filter(year == .y) %>% pull(lzstar_mw),
        inc_lzstar_mw = if_else(lzstar_mw < LZSTAR_CUT_05, 1, 0)
      )
  )

p_mw <- overtime_viz(ces_mw, "inc_lzstar_mw", "pid3", nudge_y = 0.004)
pdf(here("fig", "inc_pf_lzstar_minwage_pid3.pdf"), width = 5.2, height = 3.0)
showtext_begin()
print(p_mw + theme(text = element_text(family = "serif")))
showtext_end()
dev.off()

## Numeric summary for the SI text
mw_summary <- ces_mw %>%
  imap_dfr(
    ~ .x %>%
      filter(!is.na(pid3)) %>%
      group_by(pid3) %>%
      summarise(
        inc = mean(inc_lzstar_mw, na.rm = TRUE) * 100,
        .groups = "drop"
      ) %>%
      mutate(year = as.numeric(gsub("yr", "", .y)))
  )
saveRDS(mw_summary, file.path(out_dir, "minwage_incongruence_summary.rds"))
# Folded Additive Index ========================================================
## Share of conservative responses folded at 0.5: 1 = a perfect 50-50 split
## (maximal inconsistency), 0 = all responses on one side. Treats the eight
## items as exchangeable, which lz* does not.
ces_folded <- ces_final %>%
  map(
    ~ .x %>%
      mutate(
        prop_lib = rowMeans(across(all_of(issue_selected)), na.rm = TRUE),
        folded_inc = 1 - 2 * abs(prop_lib - 0.5)
      )
  )

p_folded <- overtime_viz(
  ces_folded, "folded_inc", "pid3",
  ymax = 0.6, nudge_y = 0.015, digits = 2
)
pdf(here("fig", "folded_index_pid3.pdf"), width = 5.2, height = 3.0)
showtext_begin()
print(p_folded + theme(text = element_text(family = "serif")))
showtext_end()
dev.off()

## Correlation between the folded index and the continuous -lz* measure
folded_corr <- ces_folded %>%
  imap_dfr(
    ~ tibble(
      Year = as.numeric(gsub("yr", "", .y)),
      Correlation = cor(
        .x$folded_inc, .x$negative_lzstar,
        use = "pairwise.complete.obs"
      )
    )
  ) %>%
  mutate(Correlation = formatC(Correlation, digits = 3, format = "f"))
saveRDS(folded_corr, file.path(out_dir, "folded_lzstar_correlation.rds"))

print(
  xtable(folded_corr %>% mutate(Year = as.integer(Year)), align = "llc"),
  include.rownames = FALSE,
  comment = FALSE,
  floating = FALSE,
  booktabs = TRUE,
  file = here("tab", "folded_lzstar_correlation.tex")
)

# Measurement Invariance Across Waves ==========================================
## Tests whether IRT item parameters are stable across survey years; without
## invariance, comparing lz* across years conflates response misfit with
## year-specific item functioning. Produces the SI's invariance tables
## (tab/measurement_invariance_{fit,lrt}.tex, tab/{discrimination,
## difficulty}_by_year.tex) and fig/measurement_invariance_facets.pdf.
library(gridExtra)

#' Format a p-value for LaTeX without overstating precision
#'
#' At CES sample sizes an invariance LRT is near-certain to reject, so the
#' table must report what was actually computed rather than a hardcoded
#' threshold.
#'
#' @param p Numeric p-value.
#' @param digits Decimal places for p-values at or above the floor.
#' @return A LaTeX-ready character string.
format_p_tex <- function(p, digits = 3) {
  floor_val <- 10^(-digits)
  if (is.na(p)) {
    return("---")
  }
  if (p < floor_val) {
    floor_txt <- sub("^0", "", format(floor_val, scientific = FALSE))
    return(sprintf("$<$%s", floor_txt))
  }
  sprintf("%.3f", p)
}

mi_items <- c(
  "health_repeal_aca", "gun_ban_rifles", "gun_concealed_carry",
  "immigration_legal", "abortion_unconditional",
  "environment_emissions", "environment_renewable", "environment_clean"
)

mi_item_labels <- c(
  "health_repeal_aca" = "Repeal ACA",
  "gun_ban_rifles" = "Ban Assault Rifles",
  "gun_concealed_carry" = "Concealed Carry",
  "immigration_legal" = "Legal Status",
  "abortion_unconditional" = "Abortion Choice",
  "environment_emissions" = "CO2 Regulation",
  "environment_renewable" = "Renewable Energy",
  "environment_clean" = "Clean Air/Water"
)

## Recode so 1 = liberal-coded response on every item
ces_mi <- ces_succinct %>%
  imap(
    ~ {
      .x %>%
        mutate(
          health_repeal_aca = if_else(health_repeal_aca == "Support", 0L, 1L),
          gun_ban_rifles = if_else(gun_ban_rifles == "Support", 1L, 0L),
          gun_concealed_carry =
            if_else(gun_concealed_carry == "Support", 0L, 1L),
          immigration_legal =
            if_else(immigration_legal == "Support", 1L, 0L),
          abortion_unconditional =
            if_else(abortion_unconditional == "Support", 1L, 0L),
          environment_emissions =
            if_else(environment_emissions == "Support", 1L, 0L),
          environment_renewable =
            if_else(environment_renewable == "Support", 1L, 0L),
          environment_clean = if_else(environment_clean == "Support", 1L, 0L)
        ) %>%
        mutate(year = gsub("yr", "", .y)) %>%
        select(all_of(mi_items), year)
    }
  ) %>%
  bind_rows()

mi_dat <- ces_mi %>%
  select(all_of(mi_items), year) %>%
  na.omit()

mi_group <- factor(mi_dat$year)
mi_item_data <- as.matrix(mi_dat[, mi_items])

## Year-by-year 2PL models: item parameters per wave ---------------------------
mi_years <- unique(mi_dat$year)
year_models <- list()
year_params <- list()

for (yr in mi_years) {
  yr_data <- mi_dat %>%
    filter(year == yr) %>%
    select(all_of(mi_items)) %>%
    as.matrix()

  mod <- mirt(yr_data, 1, itemtype = "2PL", verbose = FALSE)
  year_models[[yr]] <- mod

  params <- coef(mod, IRTpars = TRUE, simplify = TRUE)$items
  year_params[[yr]] <- data.frame(
    year = yr,
    item = rownames(params),
    a = params[, "a"],
    b = params[, "b"],
    stringsAsFactors = FALSE
  )
}

params_df <- bind_rows(year_params) %>%
  mutate(item_label = mi_item_labels[item])

a_wide <- params_df %>%
  select(item_label, year, a) %>%
  pivot_wider(names_from = year, values_from = a) %>%
  mutate(across(where(is.numeric), ~ round(.x, 3)))

b_wide <- params_df %>%
  select(item_label, year, b) %>%
  pivot_wider(names_from = year, values_from = b) %>%
  mutate(across(where(is.numeric), ~ round(.x, 3)))

## Parameter variability across waves; the SI text and fignotes cite the
## a-CV and b-SD ranges from this object.
param_variability <- params_df %>%
  group_by(item, item_label) %>%
  summarise(
    a_mean = mean(a, na.rm = TRUE),
    a_sd = sd(a, na.rm = TRUE),
    a_range = max(a, na.rm = TRUE) - min(a, na.rm = TRUE),
    a_cv = sd(a, na.rm = TRUE) / mean(a, na.rm = TRUE),
    b_mean = mean(b, na.rm = TRUE),
    b_sd = sd(b, na.rm = TRUE),
    b_range = max(b, na.rm = TRUE) - min(b, na.rm = TRUE),
    .groups = "drop"
  )

## Multi-group IRT invariance testing ------------------------------------------
mod_configural <- multipleGroup(
  mi_item_data,
  model = 1, group = mi_group, itemtype = "2PL",
  invariance = c(),
  verbose = FALSE
)

mod_metric <- multipleGroup(
  mi_item_data,
  model = 1, group = mi_group, itemtype = "2PL",
  invariance = c("slopes"),
  verbose = FALSE
)

mod_scalar <- multipleGroup(
  mi_item_data,
  model = 1, group = mi_group, itemtype = "2PL",
  invariance = c("slopes", "intercepts"),
  verbose = FALSE
)

fit_stats <- data.frame(
  Model = c("Configural", "Metric", "Scalar"),
  LogLik = c(
    mod_configural@Fit$logLik,
    mod_metric@Fit$logLik,
    mod_scalar@Fit$logLik
  ),
  AIC = c(
    mod_configural@Fit$AIC,
    mod_metric@Fit$AIC,
    mod_scalar@Fit$AIC
  ),
  BIC = c(
    mod_configural@Fit$BIC,
    mod_metric@Fit$BIC,
    mod_scalar@Fit$BIC
  ),
  npar = c(
    extract.mirt(mod_configural, "nest"),
    extract.mirt(mod_metric, "nest"),
    extract.mirt(mod_scalar, "nest")
  )
)

## Likelihood-ratio tests (more constrained model in numerator)
chi2_metric <- 2 * (mod_configural@Fit$logLik - mod_metric@Fit$logLik)
df_metric <- extract.mirt(mod_configural, "nest") -
  extract.mirt(mod_metric, "nest")
p_metric <- pchisq(chi2_metric, df = abs(df_metric), lower.tail = FALSE)

chi2_scalar <- 2 * (mod_metric@Fit$logLik - mod_scalar@Fit$logLik)
df_scalar <- extract.mirt(mod_metric, "nest") -
  extract.mirt(mod_scalar, "nest")
p_scalar <- pchisq(chi2_scalar, df = abs(df_scalar), lower.tail = FALSE)

chi2_overall <- 2 * (mod_configural@Fit$logLik - mod_scalar@Fit$logLik)
df_overall <- extract.mirt(mod_configural, "nest") -
  extract.mirt(mod_scalar, "nest")
p_overall <- pchisq(chi2_overall, df = abs(df_overall), lower.tail = FALSE)

## Figure: item parameters by item and wave ------------------------------------
p_facet_a <- ggplot(params_df, aes(x = as.numeric(year), y = a)) +
  geom_line(color = "steelblue", linewidth = 0.8) +
  geom_point(color = "steelblue", size = 2) +
  facet_wrap(~item_label, scales = "free_y", ncol = 4) +
  labs(
    title = "Discrimination (a) Parameters by Item and Year",
    x = "Year",
    y = "Discrimination"
  ) +
  theme_minimal() +
  theme(
    strip.text = element_text(size = 9, face = "bold"),
    axis.text.x = element_text(angle = 45, hjust = 1)
  ) +
  scale_x_continuous(breaks = c(2014, 2018, 2022))

p_facet_b <- ggplot(params_df, aes(x = as.numeric(year), y = b)) +
  geom_line(color = "darkred", linewidth = 0.8) +
  geom_point(color = "darkred", size = 2) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray70") +
  facet_wrap(~item_label, scales = "free_y", ncol = 4) +
  labs(
    title = "Difficulty (b) Parameters by Item and Year",
    x = "Year",
    y = "Difficulty"
  ) +
  theme_minimal() +
  theme(
    strip.text = element_text(size = 9, face = "bold"),
    axis.text.x = element_text(angle = 45, hjust = 1)
  ) +
  scale_x_continuous(breaks = c(2014, 2018, 2022))

pdf(
  here("fig", "measurement_invariance_facets.pdf"),
  width = 12, height = 8
)
grid.arrange(p_facet_a, p_facet_b, nrow = 2)
dev.off()

## Tables ----------------------------------------------------------------------
sink(here("tab", "measurement_invariance_fit.tex"))
cat("\\begin{tabular}{lrrrr}\n")
cat("\\toprule\n")
cat("Model & Log-Likelihood & AIC & BIC & Parameters \\\\\n")
cat("\\midrule\n")
for (i in 1:nrow(fit_stats)) {
  cat(sprintf(
    "%s & %s & %s & %s & %d \\\\\n",
    fit_stats$Model[i],
    formatC(fit_stats$LogLik[i], format = "f", digits = 0, big.mark = ","),
    formatC(fit_stats$AIC[i], format = "f", digits = 0, big.mark = ","),
    formatC(fit_stats$BIC[i], format = "f", digits = 0, big.mark = ","),
    fit_stats$npar[i]
  ))
}
cat("\\bottomrule\n")
cat("\\end{tabular}\n")
sink()

sink(here("tab", "discrimination_by_year.tex"))
cat("\\begin{tabular}{lcccccc}\n")
cat("\\toprule\n")
cat("Item & 2014 & 2016 & 2018 & 2020 & 2022 & 2024 \\\\\n")
cat("\\midrule\n")
for (i in 1:nrow(a_wide)) {
  row_vals <- a_wide[i, ]
  cat(sprintf(
    "%s & %.2f & %.2f & %.2f & %.2f & %.2f & %.2f \\\\\n",
    row_vals$item_label, row_vals$`2014`, row_vals$`2016`,
    row_vals$`2018`, row_vals$`2020`, row_vals$`2022`, row_vals$`2024`
  ))
}
cat("\\bottomrule\n")
cat("\\end{tabular}\n")
sink()

sink(here("tab", "difficulty_by_year.tex"))
cat("\\begin{tabular}{lcccccc}\n")
cat("\\toprule\n")
cat("Item & 2014 & 2016 & 2018 & 2020 & 2022 & 2024 \\\\\n")
cat("\\midrule\n")
for (i in 1:nrow(b_wide)) {
  row_vals <- b_wide[i, ]
  cat(sprintf(
    "%s & %.2f & %.2f & %.2f & %.2f & %.2f & %.2f \\\\\n",
    row_vals$item_label, row_vals$`2014`, row_vals$`2016`,
    row_vals$`2018`, row_vals$`2020`, row_vals$`2022`, row_vals$`2024`
  ))
}
cat("\\bottomrule\n")
cat("\\end{tabular}\n")
sink()

sink(here("tab", "measurement_invariance_lrt.tex"))
cat("\\begin{tabular}{llrrr}\n")
cat("\\toprule\n")
cat("Comparison & Test & $\\chi^2$ & df & $p$ \\\\\n")
cat("\\midrule\n")
cat(sprintf(
  "Metric vs.\\ Configural & Slope invariance & %.2f & %d & %s \\\\\n",
  chi2_metric, abs(df_metric), format_p_tex(p_metric)
))
cat(sprintf(
  "Scalar vs.\\ Metric & Intercept invariance & %.2f & %d & %s \\\\\n",
  chi2_scalar, abs(df_scalar), format_p_tex(p_scalar)
))
cat(sprintf(
  "Scalar vs.\\ Configural & Full invariance & %.2f & %d & %s \\\\\n",
  chi2_overall, abs(df_overall), format_p_tex(p_overall)
))
cat("\\bottomrule\n")
cat("\\end{tabular}\n")
sink()
