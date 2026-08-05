source(here::here("R", "utilities.R"))

# Setup ========================================================================
## Appendix robustness analyses. Each section varies one modelling choice
## from the main analysis and writes its own figures and tables.
##
## 1. Where symbolic moderates fall operationally, since the main-text
##    measure leaves them undefined.
##    -> tab/sym3_op2_distribution.tex, fig/inc_party_op_moderates_pid2.pdf
## 2. The same trend at a bottom-10% rather than 5% cutoff.
##    -> fig/inc_pf_lzstar10_pid3.pdf
## 3. Minimum wage added where available, testing whether the trend is
##    specific to social-cultural items.
##    -> fig/inc_pf_lzstar_minwage_pid3.pdf
## 4. IRT person-fit against a simpler additive index that ignores item
##    discrimination.
##    -> fig/folded_index_pid3.pdf, tab/folded_lzstar_correlation.tex
load(here("data", "tidy", "ces_final.Rda"))
load(here("data", "tidy", "ces_succinct.Rda"))

out_dir <- here("output")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

LZSTAR_CUT_05 <- -1.645 ## bottom 5% under N(0, 1); main-text threshold
LZSTAR_CUT_10 <- -1.282 ## bottom 10%, the relaxed alternative cutoff

# 1. Symbolic (3) x operational (2) distribution ===============================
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
  ymax = 0.5, nudge_y = 0.012
)
pdf(here("fig", "inc_party_op_moderates_pid2.pdf"), width = 5.2, height = 3.0)
showtext_begin()
print(p_moderates)
showtext_end()
dev.off()

# 2. Relaxed lz* threshold (bottom 10%) ========================================
ces_lz10 <- ces_final %>%
  map(~ .x %>% mutate(inc_lzstar10 = if_else(lzstar < LZSTAR_CUT_10, 1, 0)))

p_lz10 <- overtime_viz(ces_lz10, "inc_lzstar10", "pid3", nudge_y = 0.004)
pdf(here("fig", "inc_pf_lzstar10_pid3.pdf"), width = 5.2, height = 3.0)
showtext_begin()
print(p_lz10)
showtext_end()
dev.off()

# 3. Economic-item robustness (minimum wage, 2016--2022) =======================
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
print(p_mw)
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
# 4. Folded additive index =====================================================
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
print(p_folded)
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
