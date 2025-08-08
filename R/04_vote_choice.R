source(here::here("R", "utilities.R"))
source(here::here("R", "rename_lmterm.R"))
source(here::here("R", "Key_terms.R"))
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
      vote_choice = factor(vote_choice, levels = c("Democrat", "Republican", "Other"))
    )
  
  return(df)
}
ces_final <- ces_final %>%
  imap(
    ~ recode_vote_past(.x, .y)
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
        dem_n   = sum(pid3 == "Democrat", na.rm = TRUE),
        rep_pct = mean(rep_aligned[pid3 == "Republican"], na.rm = TRUE) * 100,
        rep_n   = sum(pid3 == "Republican", na.rm = TRUE),
        all_pct = mean(aligned_vote, na.rm = TRUE) * 100,
        all_n   = n()
      )
  )

aligned_summary_fmt <- aligned_summary %>%
  mutate(across(c(dem_pct, rep_pct, all_pct), ~ round(.x, 1))) %>%
  select(
    year,
    `Democrat (%)` = dem_pct,
    `Democrat N`   = dem_n,
    `Republican (%)` = rep_pct,
    `Republican N`   = rep_n,
    `All (%)` = all_pct,
    `N`   = all_n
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

## Does incongruity make difference in vote choice? ----------------------------
# add aligned_vote
ces_final <- map(ces_final, ~ .x %>%
                   mutate(
                     aligned_vote = case_when(
                       pid3 == "Democrat" & vote_choice == "Democrat" ~ 1,
                       pid3 == "Republican" & vote_choice == "Republican" ~ 1,
                       TRUE ~ 0
                     )
                   ))
### dual model -----------------------------------------------------------------
run_party_model_dual <- function(data_list, party) {
  data_list %>%
    imap(~ {
      mod <- lm(
        aligned_vote ~ SE_G + inc_lca_basic +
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

lm_dual_dem <- run_party_model_dual(ces_final, "Democrat")
lm_dual_rep <- run_party_model_dual(ces_final, "Republican")

# 내가 원하는 순서
var_order <- c(
  ## main var
  "Within-operational incongruity",
  "Symbolic-operational incongruity",
  "Republican",
  "Independent",
  
  ## Controls
  "Strong partisan",
  "Not very strong partisan",
  "Leaning partisan",
  
  "News interest: most of the time",
  "News interest: some of the time",
  "News interest: only now and then",
  "News interest: hardly at all",
  "News interest: don't know",
  
  "Woman", "Other gender",
  
  "Age",
  
  "Black", "Hispanic/Latino", "Asian", "Other race",
  
  "No High school", "High school graduate", "Some college", "2-year", "4-year", "Post-grad",
  
  "Protestant", "Catholic", "Jewish", "Other religion",
  
  "Did not watch TV in the past 24 hours",
  "Did not read newspaper in the past 24 hours",
  
  "Income: 50k to 100k",
  "Income: 100k to 150k",
  "Income: 150k or more",
  "Income: Prefer not to say"
)

# rename_lmterm 적용 후 실제 모델에 있는 term 이름 맞춰 보정
fix_order <- function(model_list, desired_order) {
  all_terms <- tibble(term = names(model_list[[1]]$model$coefficients)) %>%
    rename_lmterm() %>%
    .$term
  c(desired_order, setdiff(all_terms, desired_order))
}

order_dem <- fix_order(lm_dual_dem, var_order)
order_rep <- fix_order(lm_dual_rep, var_order)

## Dem
stargazer(
  lm_dual_dem %>% map("model"),
  se = lm_dual_dem %>% map("se_robust"),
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
  out = here("tab", "lm_dual_vtdem.tex")
)

## Rep
stargazer(
  lm_dual_rep %>% map("model"),
  se = lm_dual_rep %>% map("se_robust"),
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
  out = here("tab", "lm_dual_vtrep.tex")
)

## Coefficient plot
plot_coefs_single_party <- function(model_list, outfile, key_terms) {
  coef_plot_data <- imap_dfr(
  model_list,
  ~ {
    coefs <- coef(.x$model)
    se <- .x$se_robust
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
  filter(term %in% key_terms) %>%
  mutate(term = factor(term, levels = rev(key_terms)))

p <- ggplot(coef_plot_data_filtered,
            aes(x = estimate, y = term, color = year)) +
  geom_point(position = position_dodge(width = 0.6)) +
  geom_errorbarh(aes(xmin = conf.low, xmax = conf.high),
                 height = 0.2, position = position_dodge(width = 0.6)) +
  labs(
    x = "Coefficient Estimate",
    y = NULL
  ) +
  theme_minimal(base_size = 11) +
  theme(
    text = element_text(family = "Times New Roman"),
    legend.position = "bottom"
  )

ggsave(
  here("fig", outfile),
  plot = p,
  width = 7.5, height = 5,
  device = cairo_pdf
)
}
## Dem
plot_coefs_single_party(
  model_list = lm_dual_dem,
  outfile = "coefplot_dual_vtdem.pdf",
  key_terms = key_terms
)

## Rep
plot_coefs_single_party(
  model_list = lm_dual_rep,
  outfile = "coefplot_dual_vtrep.pdf",
  key_terms = key_terms
)