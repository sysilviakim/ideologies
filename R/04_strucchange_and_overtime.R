source(here::here("R", "utilities.R"))
load(here("data", "tidy", "ces_final.Rda"))
library(strucchange)

# Helper function to safely call confint
safe_confint <- function(bp) {
  bps <- breakpoints(bp)$breakpoints
  if (length(bps) > 0 && !all(is.na(bps))) {
    confint(bp)
  } else {
    message("No breakpoints found")
  }
}

# Within-operational ===========================================================
## Redundant visualization; here just to extract the aggregate data
p <- overtime_viz(ces_final, "inc_lzstar", "pid2", nudge_y = 0) +
  scale_y_continuous(limits = c(-0.005, 0.1))

## Reps ------------------------------------------------------------------------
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

## Dems ------------------------------------------------------------------------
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

# Symbolic-operational =========================================================
p <- overtime_viz(
  ces_final, "inc_lca_basic", "pid2",
  digits = 2, negative_adjust = TRUE
)

## Reps ------------------------------------------------------------------------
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

## Dems ------------------------------------------------------------------------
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
