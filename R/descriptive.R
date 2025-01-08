source(here::here("R", "utilities.R"))

# Setup ========================================================================
load(here("data", "tidy", "ces_final.Rda"))
crosswalk <- read_excel(here("data", "raw", "ces_variables_crosswalk.xlsx")) %>%
  clean_names()
names(crosswalk) <- gsub("x", "yr", gsub("_0", "", names(crosswalk)))

## How many people have incongruity?
incongruity_rate <- ces_final %>%
  map_dbl(~ mean(.$incongruity, na.rm = TRUE) * 100)

incongruity_rate

## What about within sym ideo group?
incongruity_by_symbolic <- ces_final %>%
  map(
    ~ .x %>%
      filter(symbolic %in% c("Liberal", "Conservative")) %>%
      group_by(symbolic) %>%
      summarise(incongruity_rate = mean(incongruity, na.rm = TRUE) * 100)
  )

incongruity_by_symbolic

## What happens if we change the standard of incongruity? (main table was .5)
