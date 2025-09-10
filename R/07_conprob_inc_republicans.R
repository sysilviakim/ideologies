source(here::here("R", "utilities.R"))
load(here("data", "tidy", "ces_final.Rda"))

# Which issue makes R incongruence?=============================================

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
  pivot_wider(names_from = year, values_from = prob)

stargazer(
  as.data.frame(condprob),
  summary = FALSE,
  rownames = FALSE,
  float = FALSE,
  digits = 1,
  header = FALSE,         
  out = here("tab", "cond_rep_inc_issue.tex")
)