# Libraries ====================================================================
## Tidyverse
library(plyr)
library(tidyverse)
library(readxl)
library(haven)
library(forcats)

## Others
library(janitor)
library(lmtest)
library(sandwich)
library(scales)
library(stargazer)
library(here)
library(assertthat)

# Custom functions =============================================================
## Copied from github.com/sysilviakim/Kmisc
pretty_condprob <- function(df, A_var, A_val, B_var, B_val,
                            output = "string", digits = 1, percent = TRUE) {
  B <- df %>%
    filter(!!as.name(B_var) == B_val)
  A <- df %>%
    filter((!!as.name(A_var) == A_val) & (!!as.name(B_var) == B_val))
  if (output != "string") {
    return(nrow(A) / nrow(B))
  } else {
    message(
      paste0(
        "Cond. on ", B_var, " == ", B_val, ", Pr(",
        A_var, " == ", A_val, ") is ",
        ifelse(
          percent == TRUE,
          paste0(round(nrow(A) / nrow(B) * 100, digits = digits), "%"),
          round(nrow(A) / nrow(B), digits = digits)
        )
      )
    )
  }
}

## Coefficient renaming
rename_lmterm <- function(x) {
  x %>%
    mutate(
      term = case_when(
        term == "incongruity:pid3Democrat" ~ "Incongruity x Democrat",
        term == "incongruity:pid3Independent" ~ "Incongruity x Independent",
        term == "incongruity:pid3Republican" ~ "Incongruity x Republican",
        term == "incongruity" ~ "Incongruity",
        term == "pid3Democrat" ~ "Democrat",
        term == "pid3Independent" ~ "Independent",
        term == "pid3Republican" ~ "Republican",
        term == "pid_strengthStrong" ~ "Strong partisan",
        term == "pid_strengthNot very strong" ~ "Not very strong partisan",
        term == "pid_strengthLean" ~ "Leaning partisan",
        term == "newsintSome of the time" ~ "News interest: some of the time",
        term == "newsintOnly now and then" ~ "News interest: only now and then",
        term == "newsintHardly at all" ~ "News interest: hardly at all",
        term == "newsintDon't know" ~ "News interest: don't know",
        term == "genderWoman" ~ "Woman",
        term == "genderOther" ~ "Other gender",
        term == "raceOther" ~ "Other race",
        term == "age" ~ "Age",
        term == "religionOther" ~ "Other religion",
        term == "media_tvNot" ~ "Did not watch TV in the past 24 hours",
        term == "media_newspaperNot" ~
          "Did not read newspaper in the past 24 hours",
        ## grepl("^state", term) ~ gsub("state", "", term),
        grepl("^educ", term) ~ gsub("educ", "", term),
        grepl("^income", term) ~ gsub("income", "Income: ", term),
        ## gsub("\\$", "\\\\\\$", term)?
        grepl("^race", term) ~ gsub("race", "", term),
        grepl("^religion", term) ~ gsub("religion", "", term),
        TRUE ~ term
      )
    )
}
