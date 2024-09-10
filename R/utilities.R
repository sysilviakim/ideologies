# Libraries ====================================================================
## Tidyverse
library(plyr)
library(tidyverse)
library(readxl)
library(haven)
library(forcats)

## Others
library(janitor)
library(gmodels)
library(patchwork)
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