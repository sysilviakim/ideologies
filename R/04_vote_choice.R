source(here::here("R", "utilities.R"))

# Setup ========================================================================
load(here("data", "tidy", "ces_final.Rda"))
crosswalk <- read_excel(here("data", "raw", "ces_variables_crosswalk.xlsx")) %>%
  clean_names()
names(crosswalk) <- gsub("x", "yr", gsub("_0", "", names(crosswalk)))

## (3) Vote Choice =============================================================
## Using presidential election response
## Except 2018 and 2016, 1 = D and 2 = R
### Re-code vote choice---------------------------------------------------------
vote_var_names <- crosswalk %>%
  filter(variable == "Past president vote") %>%
  select(starts_with("yr")) %>%
  unlist(use.names = TRUE)

vote_code_full <- list(
  yr2024 = c(
    "1" = "Harris",
    "2" = "Trump",
    "3" = "Kennedy, Jr",
    "4" = "Stein",
    "5" = "West",
    "6" = "Oliver",
    "8" = "Other",
    "9" = "Did not vote"
  ),
  yr2022 = c(
    "1" = "Biden",
    "2" = "Trump",
    "3" = "Jorgensen",
    "4" = "Hawkins",
    "5" = "Other",
    "6" = "Did not vote"
  ),
  yr2020 = c(
    "1" = "Biden",
    "2" = "Trump",
    "4" = "Other",
    "5" = "Did not vote",
    "6" = "Did not vote",
    "7" = "Not sure"
  ),
  yr2018 = c(
    "1" = "Trump",
    "2" = "Clinton",
    "3" = "Other",
    "4" = "Did not vote",
    "5" = "Not sure"
  ),
  yr2016 = c(
    "1" = "Trump",
    "2" = "Clinton",
    "3" = "Johnson",
    "4" = "Stein",
    "5" = "Other",
    "6" = "Did not vote",
    "7" = "Not sure",
    "8" = "McMullin"
  ),
  yr2014 = c(
    "1" = "Obama",
    "2" = "Romney",
    "3" = "Other",
    "4" = "Did not vote",
    "5" = "Not sure"
  )
)

candidate_party <- c(
  "Trump" = "Republican",
  "Clinton" = "Democrat",
  "Biden" = "Democrat",
  "Harris" = "Democrat",
  "Obama" = "Democrat",
  "Romney" = "Republican",
  "Kennedy, Jr" = "Other",
  "Stein" = "Other",
  "West" = "Other",
  "Oliver" = "Other",
  "Jorgensen" = "Other",
  "Hawkins" = "Other",
  "Johnson" = "Other",
  "McMullin" = "Other",
  "Other" = "Other",
  "Did not vote" = NA_character_,
  "Not sure" = NA_character_
)

recode_vote_past <- function(df, year_key) {
  vote_map <- vote_code_full[[year_key]]

  df <- df %>%
    mutate(
      candidate = vote_map[as.character(participation_turnout_past)],
      vote_choice = candidate_party[candidate],
      vote_choice = factor(
        vote_choice, levels = c("Democrat", "Republican", "Other")
      )
    )

  return(df)
}

ces_final <- ces_final %>%
  imap(
    ~ recode_vote_past(.x, .y)
  )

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

## What % of people make aligned vote choice? ----------------------------------
### Note that aligned vote means pid3 == vote_choice
aligned_summary <- ces_final %>%
  imap_dfr(
    ~ .x %>%
      filter(!is.na(symbolic), !is.na(vote_choice), !is.na(pid3)) %>%
      mutate(
        aligned_vote = case_when(
          pid3 == "Democrat" & vote_choice == "Democrat" ~ 1,
          pid3 == "Republican" & vote_choice == "Republican" ~ 1,
          TRUE ~ 0
        ),
        dem_aligned = case_when(
          pid3 == "Democrat" & vote_choice == "Democrat" ~ 1,
          pid3 == "Democrat" ~ 0
        ),
        rep_aligned = case_when(
          pid3 == "Republican" & vote_choice == "Republican" ~ 1,
          pid3 == "Republican" ~ 0
        )
      ) %>%
      summarise(
        year = gsub("yr", "", .y),
        dem_pct = mean(dem_aligned[pid3 == "Democrat"], na.rm = TRUE) * 100,
        dem_n = sum(pid3 == "Democrat", na.rm = TRUE),
        rep_pct = mean(rep_aligned[pid3 == "Republican"], na.rm = TRUE) * 100,
        rep_n = sum(pid3 == "Republican", na.rm = TRUE),
        all_pct = mean(aligned_vote, na.rm = TRUE) * 100,
        all_n = n()
      )
  )

aligned_summary_fmt <- aligned_summary %>%
  mutate(across(c(dem_pct, rep_pct, all_pct), ~ round(.x, 1))) %>%
  select(
    year,
    `Democrat (%)` = dem_pct,
    `Democrat N` = dem_n,
    `Republican (%)` = rep_pct,
    `Republican N` = rep_n,
    `All (%)` = all_pct,
    `N` = all_n
  )

stargazer(
  aligned_summary_fmt,
  type = "latex",
  summary = FALSE,
  digits = 1,
  title = "Proportion of aligned vote choice by party and overall",
  float = FALSE,
  header = FALSE,
  out = here("tab", "aligned_vtchoice_summary.tex")
)

## Does incongruence make difference in vote choice? ----------------------------
# add aligned_vote
ces_final <- ces_final %>%
  map(
    ~ .x %>%
      mutate(
        aligned_vote = case_when(
          pid3 == "Democrat" & vote_choice == "Democrat" ~ 1,
          pid3 == "Republican" & vote_choice == "Republican" ~ 1,
          TRUE ~ 0
        )
      )
  )

### lz ver. --------------------------------------------------------------------
run_party_model <- function(data_list, party) {
  data_list %>%
    imap(
      ~ {
        mod <- lm(
          aligned_vote ~ inc_lz + inc_lca_basic +
            pid_strength + newsint + gender + age + race + educ + religion +
            media_tv + media_newspaper + state + income,
          data = filter(.x, pid3 == party)
        )
        names(mod$coefficients) <- tibble(term = names(mod$coefficients)) %>%
          rename_lmterm() %>%
          .$term

        list(
          model = mod,
          se_robust = sqrt(diag(vcovHC(mod, type = "HC0")))
        )
      }
    )
}

lm_vtchoice_dem <- run_party_model(ces_final, "Democrat")
lm_vtchoice_rep <- run_party_model(ces_final, "Republican")

order_dem <- fix_order(lm_vtchoice_dem, order_vec)
order_rep <- fix_order(lm_vtchoice_rep, order_vec)

## Dem
stargazer(
  lm_vtchoice_dem %>% map("model"),
  se = lm_vtchoice_dem %>% map("se_robust"),
  column.labels = c("2014", "2016", "2018", "2020", "2022", "2024"),
  dep.var.caption = "Aligned Vote (Democrats)",
  dep.var.labels.include = FALSE,
  omit = c("^state", "Constant"),
  digits = 3,
  float = FALSE,
  omit.stat = c("ser", "f"),
  model.numbers = FALSE,
  star.cutoffs = c(0.05, 0.01, 0.001),
  header = FALSE,
  no.space = TRUE,
  order = order_dem,
  out = here("tab", "lm_vtdem.tex")
)

## Rep
stargazer(
  lm_vtchoice_rep %>% map("model"),
  se = lm_vtchoice_rep %>% map("se_robust"),
  column.labels = c("2014", "2016", "2018", "2020", "2022", "2024"),
  dep.var.caption = "Aligned Vote (Republicans)",
  dep.var.labels.include = FALSE,
  omit = c("^state", "Constant"),
  digits = 3,
  float = FALSE,
  omit.stat = c("ser", "f"),
  model.numbers = FALSE,
  star.cutoffs = c(0.05, 0.01, 0.001),
  header = FALSE,
  no.space = TRUE,
  order = order_rep,
  out = here("tab", "lm_vtrep.tex")
)

## Coefficient plots (using utility function)
## Dem
plot_coefs_single_party(
  model_list = lm_vtchoice_dem,
  outfile = "coefplot_vtdem.pdf",
  terms = key_terms
)

## Rep
plot_coefs_single_party(
  model_list = lm_vtchoice_rep,
  outfile = "coefplot_vtrep.pdf",
  terms = key_terms
)

### lzstar ver.------------------------------------------------------------
run_party_model_star <- function(data_list, party) {
  data_list %>%
    imap(~ {
      mod <- lm(
        aligned_vote ~ inc_lzstar + inc_lca_basic +
          pid_strength + newsint + gender + age + race + educ + religion +
          media_tv + media_newspaper + state + income,
        data = filter(.x, pid3 == party)
      )
      names(mod$coefficients) <- tibble(term = names(mod$coefficients)) %>%
        rename_lmterm() %>%
        .$term

      list(
        model = mod,
        se_robust = sqrt(diag(vcovHC(mod, type = "HC0")))
      )
    })
}

lm_vtchoice_dem_star <- run_party_model_star(ces_final, "Democrat")
lm_vtchoice_rep_star <- run_party_model_star(ces_final, "Republican")

order_dem_star <- fix_order(lm_vtchoice_dem_star, order_vec)
order_rep_star <- fix_order(lm_vtchoice_rep_star, order_vec)

## Dem
stargazer(
  lm_vtchoice_dem_star %>% map("model"),
  se = lm_vtchoice_dem_star %>% map("se_robust"),
  column.labels = c("2014", "2016", "2018", "2020", "2022", "2024"),
  dep.var.caption = "Aligned Vote (Democrats)",
  dep.var.labels.include = FALSE,
  omit = c("^state", "Constant"),
  digits = 3,
  float = FALSE,
  omit.stat = c("ser", "f"),
  model.numbers = FALSE,
  star.cutoffs = c(0.05, 0.01, 0.001),
  header = FALSE,
  no.space = TRUE,
  order = order_dem,
  out = here("tab", "lm_vtdem_star.tex")
)

## Rep
stargazer(
  lm_vtchoice_rep_star %>% map("model"),
  se = lm_vtchoice_rep_star %>% map("se_robust"),
  column.labels = c("2014", "2016", "2018", "2020", "2022", "2024"),
  dep.var.caption = "Aligned Vote (Republicans)",
  dep.var.labels.include = FALSE,
  omit = c("^state", "Constant"),
  digits = 3,
  float = FALSE,
  omit.stat = c("ser", "f"),
  model.numbers = FALSE,
  star.cutoffs = c(0.05, 0.01, 0.001),
  header = FALSE,
  no.space = TRUE,
  order = order_rep,
  out = here("tab", "lm_vtrep_star.tex")
)

## Coefficient plots -- full ver. (using utility function with x_limits)
## Dem
plot_coefs_single_party(
  model_list = lm_vtchoice_dem_star,
  outfile = "coefplot_vtdem_star.pdf",
  terms = key_terms,
  x_limits = c(-0.4, 0.4),
  single_legend_row = TRUE
)

## Rep
plot_coefs_single_party(
  model_list = lm_vtchoice_rep_star,
  outfile = "coefplot_vtrep_star.pdf",
  terms = key_terms,
  x_limits = c(-0.4, 0.4),
  single_legend_row = TRUE
)

## Coefficient plots - succinct ver. (using utility function with height=3)
## Dem
plot_coefs_single_party(
  model_list = lm_vtchoice_dem_star,
  outfile = "coefplot_vtdem_star_sum.pdf",
  terms = sum_terms,
  x_limits = c(-0.4, 0.4),
  height = 3,
  single_legend_row = TRUE
)

## Rep
plot_coefs_single_party(
  model_list = lm_vtchoice_rep_star,
  outfile = "coefplot_vtrep_star_sum.pdf",
  terms = sum_terms,
  x_limits = c(-0.4, 0.4),
  height = 3,
  single_legend_row = TRUE
)
