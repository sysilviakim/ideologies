source(here::here("R", "utilities.R"))
source(here::here("R", "rename_lmterm.R"))
source(here::here("R", "Key_terms.R"))
# Setup ========================================================================
load(here("data", "tidy", "ces_final.Rda"))
crosswalk <- read_excel(here("data", "raw", "ces_variables_crosswalk.xlsx")) %>%
  clean_names()
names(crosswalk) <- gsub("x", "yr", gsub("_0", "", names(crosswalk)))

# Correlation ==================================================================
## correlation between opr incongruence and sym-opr incongruence -----------------
## Note that opr is continuous but sym-opr is binary.
inc_cor <- function(df, group_label = "All") {
  df %>%
    filter(!is.na(negative_lzstar), !is.na(inc_lca_basic)) %>%
    summarise(
      n = n(),
      cor = cor(negative_lzstar, inc_lca_basic),
      .groups = "drop"
    ) %>%
    mutate(group = group_label)
}

correlation_by_year <- ces_final %>%
  imap_dfr(~ {
    all <- inc_cor(.x, "All")
    dem <- inc_cor(filter(.x, pid3 == "Democrat"), "Democrat")
    rep <- inc_cor(filter(.x, pid3 == "Republican"), "Republican")
    ind <- inc_cor(filter(.x, pid3 == "Independent"), "Independent")
    
    bind_rows(all, dem, rep, ind) %>%
      mutate(year = .y)
  }) %>%
  select(year, group, cor, n)
 
correlation_by_year <- correlation_by_year %>%
  mutate(year = as.numeric(gsub("yr", "", year)))

# wide format
cor_n_table <- correlation_by_year %>%
  pivot_wider(
    names_from = year,
    values_from = c(cor, n),
    names_glue = "{year}_{.value}"
  ) %>%
  arrange(factor(group, levels = c("All", "Democrat", "Republican", "Independent"))) %>%
  mutate(across(where(is.numeric), round, 3))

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

cor_n_table %>%
  kbl(
    format = "latex",
    booktabs = TRUE,
    align = "lcccccccccccccc",
    escape = TRUE
  ) %>%
  add_header_above(c(" " = 1,
                     "2014" = 2,
                     "2016" = 2,
                     "2018" = 2,
                     "2020" = 2,
                     "2022" = 2,
                     "2024" = 2)) %>%
  save_kable("tab/corr_overtime.tex")