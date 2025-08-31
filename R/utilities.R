# Libraries ====================================================================
library(MCMCpack)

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
library(mirt)
library(hIRT)
library(poLCA)
library(broom)
library(showtext)
library(nnet)
library(ggeffects)
library(kableExtra)

## Non-CRAN
library(Kmisc)

# Custom settings ==============================================================
pid3_color <- c(
  "Democrat" = "#67a9cf",
  "Republican" = "#b2182b",
  "Independent" = "darkgray",
  ## Ideologies
  "Liberal" = "#67a9cf",
  "Conservative" = "#b2182b"
)

issue_areas <- c(
  "health_repeal_aca", "gun_ban_rifles", "gun_concealed_carry",
  "immigration_legal", "abortion_unconditional", "abortion_insurance",
  "abortion_expenditure", "environment_emissions", "environment_renewable",
  "environment_clean", "environment_efficiency", "minimum_wage"
)

key_terms <- c(
  # incongruity
  "Within-operational incongruity",
  "Symbolic-operational incongruity",
  # Partisanship
  "Independent", "Republican",
  "Leaning partisan", "Not very strong partisan", "Strong partisan",
  
  # News interest
  "News interest: some of the time",
  "News interest: only now and then",
  "News interest: hardly at all",
  "News interest: don't know",
  
  # Gender
  "Woman", "Other gender",
  
  # Age
  "Age",
  
  # Race
  "Black", "Hispanic/Latino", "Asian", "Other race",
  
  # Education
  "High school graduate", "Some college", "2-year", "4-year", "Post-grad",
  
  # Religion
  "Catholic", "Jewish", "Other religion",
  
  # Media use
  "Did not watch TV in the past 24 hours",
  "Did not read newspaper in the past 24 hours",
  
  # Income
  "Income: 50k to 100k",
  "Income: 100k to 150k",
  "Income: 150k or more",
  "Income: Prefer not to say"
)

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
rename_lmterm <- function(df) {
  df %>%
    mutate(term = case_when(
      term == "inc_lzstar" ~ "Within-operational incongruity",
      term == "inc_lz" ~ "Within-operational incongruity",
      term == "inc_lca_basic" ~ "Symbolic-operational incongruity",
      term == "inc_lca_covariates" ~ "Symbolic-operational incongruity",
      term == "inc_lzstar:pid3Republican" ~ "Within-operational incongruity x Repulican",
      term == "inc_lzstar:pid3Democrat" ~ "Within-operational incongruity x Democrat",
      term == "inc_lzstar:pid3Independent" ~ "Within-operational incongruity x Independent",
      term == "inc_lz:pid3Republican" ~ "Within-operational incongruity x Repulican",
      term == "inc_lz:pid3Democrat" ~ "Within-operational incongruity x Democrat",
      term == "inc_lz:pid3Independent" ~ "Within-operational incongruity x Independent",
      term == "inc_lca_basic:pid3Republican" ~ "Symbolic-operational incongruity x Repulican",
      term == "inc_lca_basic:pid3Democrat" ~ "Symbolic-operational incongruity x Democrat",
      term == "inc_lca_basic:pid3Independent" ~ "Symbolic-operational incongruity x Independent",
      term == "inc_lca_covariates:pid3Republican" ~ "Symbolic-operational incongruity x Repulican",
      term == "inc_lca_covariates:pid3Democrat" ~ "Symbolic-operational incongruity x Democrat",
      term == "inc_lca_covariates:pid3Independent" ~ "Symbolic-operational incongruity x Independent",
      term == "pid3Republican:inc_lca_basic" ~ "Symbolic-operational incongruity x Repulican",
      term == "pid3Democrat:inc_lca_basic" ~ "Symbolic-operational incongruity x Democrat",
      term == "pid3Independent:inc_lca_basic" ~ "Symbolic-operational incongruity x Independent",
      term == "pid3Republican" ~ "Republican",
      term == "pid3Democrat" ~ "Democrat",
      term == "pid3Independent" ~ "Independent",
      term == "pid_strengthStrong" ~ "Strong partisan",
      term == "pid_strengthNot very strong" ~ "Not very strong partisan",
      term == "pid_strengthLean" ~ "Leaning partisan",
      term == "genderWoman" ~ "Woman",
      term == "genderOther" ~ "Other gender",
      term == "raceBlack" ~ "Black",
      term == "raceHispanic/Latino" ~ "Hispanic/Latino",
      term == "raceAsian" ~ "Asian",
      term == "raceOther" ~ "Other race",
      term == "educNo HS" ~ "No High school",
      term == "educHigh school graduate" ~ "High school graduate",
      term == "educSome college" ~ "Some college",
      term == "educ2-year" ~ "2-year",
      term == "educ4-year" ~ "4-year",
      term == "educPost-grad" ~ "Post-grad",
      term == "religionProtestant" ~ "Protestant",
      term == "religionCatholic" ~ "Catholic",
      term == "religionJewish" ~ "Jewish",
      term == "religionOther" ~ "Other religion",
      term == "newsintMost of the time" ~ "News interest: most of the time",
      term == "newsintSome of the time" ~ "News interest: some of the time",
      term == "newsintOnly now and then" ~ "News interest: only now and then",
      term == "newsintHardly at all" ~ "News interest: hardly at all",
      term == "newsintDon't know" ~ "News interest: don't know",
      term == "media_tvwatched" ~ "Media: TV",
      term == "media_tvNot" ~ "Did not watch TV in the past 24 hours",
      term == "media_newspaperread" ~ "Media: Newspaper",
      term == "media_newspaperNot" ~ "Did not read newspaper in the past 24 hours",
      term == "income50k to 100k" ~ "Income: 50k to 100k",
      term == "income100k to 150k" ~ "Income: 100k to 150k",
      term == "income150k or more" ~ "Income: 150k or more",
      term == "incomePrefer not to say" ~ "Income: Prefer not to say",
      term == "age" ~ "Age",
      TRUE ~ term 
    ))
}

## Over-time plot wrapper
overtime_viz <- function(dl, var, subgroup = NULL, ymax = 0.4, 
                         nudge_y = -0.02, digits = NULL,
                         negative_adjust = FALSE) {
  if (grepl("_v2", var)) {
    ## Don't plot 2014 but keep it in the x-axis
    dl <- dl[-1]
  }
  
  if (is.null(subgroup)) {
    p <- dl %>%
      map_dfr(
        ~ .x %>%
          ungroup() %>%
          summarise(
            !!as.name(var) := mean(!!as.name(var), na.rm = TRUE),
            n = n()
          ),
        .id = "year"
      ) %>%
      mutate(year = as.numeric(gsub("yr", "", year))) %>%
      ggplot(., aes(x = year, y = !!as.name(var)))
  } else if (subgroup %in% c("pid3", "pid2", "symbolic")) {
    p <- dl %>%
      map_dfr(
        ~ .x %>%
          group_by(!!as.name(subgroup)) %>%
          summarise(
            !!as.name(var) := mean(!!as.name(var), na.rm = TRUE),
            n = n()
          ),
        .id = "year"
      ) %>%
      mutate(year = as.numeric(gsub("yr", "", year))) %>%
      filter(!is.na(!!as.name(subgroup)))
    if (grepl("pid", var)) {
      p <- p %>%
        filter(!!as.name(subgroup) != "Independent") %>%
        mutate(!!as.name(subgroup) := factor(pid3, levels = c("Democrat", "Republican")))
    }
    
    p <- p %>%
      ggplot(
        ., aes(
          x = year, y = !!as.name(var), group = !!as.name(subgroup),
          color = !!as.name(subgroup), fill = !!as.name(subgroup),
          shape = !!as.name(subgroup)
        )
      )
  }
  
  p <- p +
    geom_line() +
    geom_point() +
    ## geom_smooth with lighter color
    geom_smooth(
      method = "lm",
      color = "gray",
      fill = "lightgray",
      linetype = "dashed"
    ) +
    geom_errorbar(
      aes(
        ymin = !!as.name(var) - 1.96 * (sd(!!as.name(var), na.rm = TRUE) / sqrt(n)),
        ymax = !!as.name(var) + 1.96 * (sd(!!as.name(var), na.rm = TRUE) / sqrt(n))
      ),
      width = 0.2
    ) +
    labs(
      x = "Year",
      y = "Incongruity Score"
    ) +
    geom_text(
      aes(label = formatC(!!as.name(var), 3, format = "f")),
      # hjust = 0,
      vjust = 0,
      # nudge_x = 0.1,
      nudge_y = nudge_y,
      family = "CM Roman",
      show.legend = FALSE
    ) +
    scale_y_continuous(limits = c(0, ymax), breaks = seq(0, ymax, 0.1)) +
    theme_bw() + 
    theme_minimal() + 
    scale_x_continuous(limits = c(2014, 2024), breaks = seq(2014, 2024, by = 2))
  
  if (!is.null(digits)) {
    if (!is.numeric(digits)) {
      stop("`digits` must be numeric.")
    }
    scaleFUN <- function(x) sprintf(paste0("%.", digits, "f"), x)
    p <- p + 
      scale_y_continuous(
        limits = c(0, ymax),
        breaks = seq(0, ymax, 0.1),
        labels = scaleFUN
      )
  }
  
  if (isTRUE(negative_adjust)) {
    ## For y-axis labels, add one space
    if (!is.null(digits)) {
      scaleFUN2 <- function(x) sprintf(paste0(" %.", digits, "f"), x)
      p <- p + 
        scale_y_continuous(
          limits = c(0, ymax),
          breaks = seq(0, ymax, 0.1),
          labels = scaleFUN2
        )
    }
  }
  
  if (!is.null(subgroup)) {
    if (subgroup %in% c("pid3", "pid2", "symbolic")) {
      p <- p + 
        scale_color_manual(values = pid3_color) +
        scale_fill_manual(values = pid3_color) + 
        labs(color = "", fill = "", shape = "") + 
        theme(legend.title = element_blank())
    }
  }
  return(pdf_default(p) + theme(legend.position = "bottom"))
}

area_diff_viz <- function(dl, var, ymin = -1, ymax = 1) {
  areas <- c("health", "gun", "immigration", "abortion", "environment")
  if (grepl("_v2", var)) {
    areas <- c(areas, "minimum_wage")
  }
  
  temp <- dl %>%
    map(
      ~ {
        out <- .x %>%
          ## group split but keep grouping variable and make it list name
          group_split(pid3, .keep = TRUE) %>%
          `names<-`({.} %>% map(~ .x$pid3[1]) %>% unlist()) %>%
          map(
            function(x) x %>%
              select(-pid3) %>%
              group_by(!!as.name(var)) %>%
              summarise(
                health = mean(health, na.rm = TRUE),
                gun = mean(gun, na.rm = TRUE),
                immigration = mean(immigration, na.rm = TRUE),
                abortion = mean(abortion, na.rm = TRUE),
                environment = mean(environment, na.rm = TRUE),
                ## If minimum_wage exists, keep it. Otherwise, skip
                minimum_wage = if ("minimum_wage" %in% names(.x)) {
                  mean(minimum_wage, na.rm = TRUE)
                }
              )
          )
        ## Score for those incongruous - score for those congruous
        ## Incongruity == 1 - Incongruity == 0
        out <- out %>%
          map_dfr(~ .x[2, -1] - .x[1, -1], .id = "pid3") %>%
          mutate(across(!pid3, ~ round(.x, 3)))
        return(out)
      }
    )
  temp <- temp %>%
    bind_rows(.id = "year") %>%
    mutate(year = as.numeric(gsub("yr", "", year))) %>%
    filter(pid3 != "Independent")
  
  if (grepl("_v2", var)) {
    temp <- temp %>%
      ## If year == 2014, make all numbers 0
      mutate(across(health:minimum_wage, ~ ifelse(year == 2014, 0, .x)))
  }
  
  p_list <- areas %>%
    set_names(., .) %>%
    map(
      ~ {
        p <- ggplot(
          temp,
          ## Y-var must be .x
          aes(x = as.factor(year), y = .data[[.x]], color = NULL, fill = pid3)
        ) +
          geom_col() +
          labs(
            x = "Year",
            y = "Difference",
            title = gsub("^([a-z])", "\\U\\1", gsub("_", " ", .x), perl = TRUE)
          ) +
          theme_minimal() +
          theme_bw() +
          theme(legend.position = "bottom") +
          scale_fill_manual(values = pid3_color) +
          scale_y_continuous(limits = c(ymin, ymax))
        pdf_default(p) + 
          theme(legend.title = element_blank())
      }
    )
  return(p_list)
}

## Variable order
order_vec <- c(
  ## main var
  "Within-operational incongruity",
  "Symbolic-operational incongruity",
  "Republican",
  "Independent",
  "Within-operational incongruity x Republican",
  "Within-operational incongruity x Independent",
  "Symbolic-operational incongruity x Republican",
  "Symbolic-operational incongruity x Independent",
  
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
