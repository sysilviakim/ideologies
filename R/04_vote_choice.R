source(here::here("R", "utilities.R"))
source(here::here("R", "rename_lmterm.R"))
# Setup ========================================================================
load(here("data", "tidy", "ces_final.Rda"))
crosswalk <- read_excel(here("data", "raw", "ces_variables_crosswalk.xlsx")) %>%
  clean_names()
names(crosswalk) <- gsub("x", "yr", gsub("_0", "", names(crosswalk)))

## (3) Vote Choice -------------------------------------------------------------
## Using presidential election response
## Except 2018 and 2016, 1 = D and 2 = R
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


### Which ideology correlates with vote choice more?
