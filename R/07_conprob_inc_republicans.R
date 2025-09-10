source(here::here("R", "utilities.R"))
library(xtable)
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
  pivot_wider(names_from = year, values_from = prob) %>%
  rename(Issue = issue)

df <- as.data.frame(condprob)

# Choose 50% threshold
thresh_pct <- 50

# Which columns are numeric in the original data?
num_cols <- vapply(df, is.numeric, logical(1))

# Helper: detect if a numeric column is proportions (0–1) or percents (0–100)
is_proportion <- function(x) is.finite(max(x, na.rm = TRUE)) && max(x, na.rm = TRUE) <= 1

# Format one numeric column to character, adding \alert{} if > 50%
fmt_num_col <- function(col) {
  prop <- is_proportion(col)
  shown_vals <- if (prop) 100 * col else col         # what we print
  cmp_vals   <- if (prop) 100 * col else col         # what we compare
  out <- sprintf("%.1f", shown_vals)                 # one decimal place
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

# Alignment: first col left, rest right (equivalent to "lrrrrrrr")
align_vec <- c("ll", rep("r", ncol(df_fmt) - 1))

tab <- xtable(df_fmt, align = align_vec)

print(
  tab,
  include.rownames = FALSE,
  floating = FALSE,
  booktabs = TRUE,
  sanitize.text.function = identity,     # keep \alert{}
  file = here("tab", "cond_rep_inc_issue.tex")
)
